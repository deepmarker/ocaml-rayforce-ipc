open! Core
open! Async
open! Rayforce_ipc
module Client = Rayforce_ipc_async.Conn
module Server = Rayforce_ipc_server.Server

let seen_async = Ivar.create ()

let on_async (_ : Server.Peer.t) v =
  Ivar.fill_if_empty seen_async v;
  return ()
;;

let server_trace = [ Value.Frame { file = "srv.rfl"; line = 3; col = 7 }; Value.More 2 ]

let on_sync (peer : Server.Peer.t) = function
  | Value.String "boom" -> failwith "boom"
  | Value.String "traced" ->
    return (Value.Error { code = "domain"; message = "traced"; trace = server_trace })
  | Value.String "asked?" -> return (Value.Bool (Server.Peer.error_traces peer))
  | v -> return v
;;

let authenticate ~user ~password =
  return (String.equal user "u" && String.equal password "p")
;;

let start ?authenticate () =
  Server.create
    ?authenticate
    ~where_to_listen:Tcp.Where_to_listen.of_port_chosen_by_os
    ~on_async
    ~on_sync
    ()
;;

let connect ?user ?password server =
  Client.connect ?user ?password ~host:"127.0.0.1" ~port:(Server.listening_port server) ()
;;

let check b msg = if not b then failwith msg

(* A client from before error traces: it greets with no capability, so it
   must get the second handshake byte and the error record it always did. *)
let legacy_client server =
  let%bind _socket, reader, writer =
    Tcp.connect
      (Tcp.Where_to_connect.of_host_and_port
         { host = "127.0.0.1"; port = Server.listening_port server })
  in
  Writer.write_bytes
    writer
    (Bytes.of_char_list [ Char.of_int_exn Wire.wire_version; '\000' ]);
  let resp = Bytes.create 2 in
  let%bind (`Ok | `Eof _) = Reader.really_read reader resp in
  check (Char.to_int (Bytes.get resp 1) = 0) "legacy client sees no capability";
  let request = Value.String "traced" in
  let buf = Iobuf.create ~len:(Wire.frame_size request) in
  Wire.fill_frame buf ~msgtype:Sync request;
  Iobuf.flip_lo buf;
  Writer.write writer (Iobuf.to_string buf);
  let header = Bytes.create Wire.header_len in
  let%bind (`Ok | `Eof _) = Reader.really_read reader header in
  let header = Wire.consume_header (Iobuf.of_bytes header) in
  let payload = Bytes.create header.payload_len in
  let%bind (`Ok | `Eof _) = Reader.really_read reader payload in
  check
    (String.equal (Bytes.to_string payload) "\x7fdomain\x00\x00\x06traced")
    "legacy client gets the error record with no flag and no trace";
  Writer.close writer
;;

let check_traces client =
  let%bind asked = Client.send_sync client (String "asked?") >>| Or_error.ok_exn in
  check
    (match asked with
     | Value.Bool true -> true
     | _ -> false)
    "client asked for traces";
  let%bind err = Client.send_sync client (String "traced") >>| Or_error.ok_exn in
  check
    (match err with
     | Value.Error { trace; _ } ->
       Sexp.equal
         ([%sexp_of: Value.trace_entry list] trace)
         ([%sexp_of: Value.trace_entry list] server_trace)
     | _ -> false)
    "client receives the trace";
  return ()
;;

let main () =
  let%bind server = start () in
  let%bind client = connect server >>| Or_error.ok_exn in
  let table =
    Value.table
      [ "x", Value.ints [| 1L; 2L |]
      ; "s", Value.syms [| Sym.intern "a"; Sym.intern "b" |]
      ]
  in
  let%bind echoed = Client.send_sync client table >>| Or_error.ok_exn in
  check (Value.nrows echoed = 2 && Value.ncols echoed = 2) "table echo";
  Client.send_async client (Value.Int 7L);
  let%bind got = Ivar.read seen_async in
  check
    (match got with
     | Value.Int 7L -> true
     | _ -> false)
    "async delivered";
  let%bind err = Client.send_sync client (String "boom") >>| Or_error.ok_exn in
  check
    (match err with
     | Value.Error _ -> true
     | _ -> false)
    "handler exception is an Error value";
  let%bind again = Client.send_sync client (Int 1L) >>| Or_error.ok_exn in
  check
    (match again with
     | Value.Int 1L -> true
     | _ -> false)
    "connection survives an error";
  let%bind () = check_traces client in
  let%bind () = legacy_client server in
  let%bind () = Client.close client in
  let%bind () = Server.close server in
  (* credentials *)
  let%bind server = start ~authenticate () in
  let%bind bad = connect server ~user:"u" ~password:"nope" in
  check (Or_error.is_error bad) "bad password refused";
  let%bind none = connect server in
  check (Or_error.is_error none) "missing credentials refused";
  let%bind good = connect server ~user:"u" ~password:"p" >>| Or_error.ok_exn in
  let%bind r = Client.send_sync good (Int 3L) >>| Or_error.ok_exn in
  check
    (match r with
     | Value.Int 3L -> true
     | _ -> false)
    "authenticated call";
  let%bind () = Client.close good in
  Server.close server
;;

let () =
  Thread_safe.block_on_async_exn (fun () ->
    let%map () = main () in
    print_endline "test_server: ok")
;;
