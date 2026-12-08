open! Core

type step =
  | Field of string
  | Index of int

type error =
  { path : step list
  ; message : string
  }

type 'a mapping = ('a, error) result

type 'a t =
  { decode : Value.t -> 'a mapping
  ; encode : 'a -> Value.t mapping
  }

type 'a fields =
  { names : string list
  ; read : Value.t String.Map.t -> 'a mapping
  ; write : 'a -> (string * Value.t) list mapping
  }

let error message = Error { path = []; message }
let at step = Result.map_error ~f:(fun e -> { e with path = step :: e.path })

let error_to_string { path; message } =
  let segment = function
    | Field name -> sprintf "[%S]" name
    | Index i -> sprintf "[%d]" i
  in
  "$" ^ String.concat (List.map path ~f:segment) ^ ": " ^ message
;;

let decode t = t.decode
let encode t = t.encode

let make ~decode ~encode =
  let lift f x = Result.map_error (f x) ~f:(fun message -> { path = []; message }) in
  { decode = lift decode; encode = lift encode }
;;

let map t ~decode ~encode =
  { decode = (fun v -> Result.map (t.decode v) ~f:decode)
  ; encode = (fun x -> t.encode (encode x))
  }
;;

let value = { decode = Result.return; encode = Result.return }

let rec is_null = function
  | Value.Null -> true
  | Atom_flags (flags, v) -> flags land 1 <> 0 || is_null v
  | _ -> false
;;

let rec unwrap = function
  | Value.Atom_flags (_, v) -> unwrap v
  | v -> v
;;

let atom name project inject =
  { decode =
      (fun v ->
        if is_null v
        then error ("expected " ^ name ^ ", got null")
        else (
          match project (unwrap v) with
          | Some x -> Ok x
          | None -> error ("expected " ^ name)))
  ; encode = (fun x -> Ok (inject x))
  }
;;

let sym =
  atom
    "symbol"
    (function
      | Value.Sym s -> Some s
      | _ -> None)
    (fun s -> Value.Sym s)
;;

let string =
  atom
    "string"
    (function
      | Value.String s -> Some s
      | _ -> None)
    (fun s -> Value.String s)
;;

let bool =
  atom
    "bool"
    (function
      | Value.Bool b -> Some b
      | _ -> None)
    (fun b -> Value.Bool b)
;;

let i64 =
  atom
    "i64"
    (function
      | Value.Int n -> Some n
      | _ -> None)
    (fun n -> Value.Int n)
;;

let f64 =
  atom
    "f64"
    (function
      | Value.Float n -> Some n
      | _ -> None)
    (fun n -> Value.Float n)
;;

let timestamp =
  atom
    "timestamp"
    (function
      | Value.Timestamp n -> Some n
      | _ -> None)
    (fun n -> Value.Timestamp n)
;;

let nullable ?(is_sentinel = fun _ -> false) ?(null = Value.Null) t =
  { decode =
      (fun v ->
        if is_null v || is_sentinel (unwrap v)
        then Ok None
        else Result.map (t.decode v) ~f:Option.some)
  ; encode =
      (function
        | None -> Ok null
        | Some x -> t.encode x)
  }
;;

let traverse arr ~f =
  let open Result.Let_syntax in
  let rec loop i items =
    if i = Array.length arr
    then Ok (Array.of_list (List.rev items))
    else (
      let%bind item = at (Index i) (f arr.(i)) in
      loop (i + 1) (item :: items))
  in
  loop 0 []
;;

let list t =
  { decode =
      (function
        | Value.List items -> traverse items ~f:t.decode
        | _ -> error "expected list")
  ; encode =
      (fun items -> Result.map (traverse items ~f:t.encode) ~f:(fun a -> Value.List a))
  }
;;

let accept_list t element ~convert =
  let list = list element in
  { t with
    decode =
      (function
        | Value.List _ as v -> Result.map (list.decode v) ~f:convert
        | v -> t.decode v)
  }
;;

let column name tag =
  let check c =
    if Column.tag c = tag then Ok c else error ("expected " ^ name ^ " vector")
  in
  { decode =
      (function
        | Value.Col c -> check c
        | _ -> error ("expected " ^ name ^ " vector"))
  ; encode = (fun c -> Result.map (check c) ~f:(fun c -> Value.Col c))
  }
;;

let sym_column = column "symbol" Tag.sym
let timestamp_column = column "timestamp" Tag.timestamp
let f64_column = column "f64" Tag.f64

let field name t =
  { names = [ name ]
  ; read =
      (fun entries ->
        at
          (Field name)
          (match Map.find entries name with
           | Some v -> t.decode v
           | None -> error "missing field"))
  ; write = (fun x -> Result.map (at (Field name) (t.encode x)) ~f:(fun v -> [ name, v ]))
  }
;;

let both a b =
  let open Result.Let_syntax in
  { names = a.names @ b.names
  ; read =
      (fun entries ->
        let%bind x = a.read entries in
        let%map y = b.read entries in
        x, y)
  ; write =
      (fun (x, y) ->
        let%bind xs = a.write x in
        let%map ys = b.write y in
        xs @ ys)
  }
;;

let map_fields fields ~decode ~encode =
  { names = fields.names
  ; read = (fun entries -> Result.map (fields.read entries) ~f:decode)
  ; write = (fun x -> fields.write (encode x))
  }
;;

let entries_map entries =
  match String.Map.of_alist entries with
  | `Ok entries -> Ok entries
  | `Duplicate_key name -> at (Field name) (error "duplicate field")
;;

let structure fields ~read ~write =
  let open Result.Let_syntax in
  let schema = entries_map (List.map fields.names ~f:(fun name -> name, ())) in
  { decode =
      (fun v ->
        let%bind schema = schema in
        let%bind entries = read schema v in
        fields.read entries)
  ; encode =
      (fun value ->
        let%bind _ = schema in
        let%bind entries = fields.write value in
        write entries)
  }
;;

let symbols = function
  | Value.Col c when Column.tag c = Tag.sym ->
    Ok (Array.init (Column.length c) ~f:(Column.get_sym c))
  | v -> decode (list sym) v
;;

let dict fields =
  let open Result.Let_syntax in
  structure
    fields
    ~read:(fun schema -> function
       | Value.Dict (keys, values) ->
         let%bind keys = symbols keys in
         let%bind values =
           match values with
           | Value.List items -> Ok items
           | Value.Col c when Column.tag c = Tag.sym ->
             Ok
               (Array.init (Column.length c) ~f:(fun i -> Value.Sym (Column.get_sym c i)))
           | _ -> error "expected list or symbol vector for dictionary values"
         in
         if Array.length keys <> Array.length values
         then error "different numbers of dictionary keys and values"
         else (
           let pairs =
             Array.map2_exn keys values ~f:(fun key v -> Sym.to_string key, v)
           in
           let%bind entries = entries_map (Array.to_list pairs) in
           match
             Map.keys entries |> List.find ~f:(fun name -> not (Map.mem schema name))
           with
           | None -> Ok entries
           | Some name -> at (Field name) (error "unknown field"))
       | _ -> error "expected dictionary")
    ~write:(fun entries ->
      let keys =
        Value.syms (Array.of_list_map entries ~f:(fun (name, _) -> Sym.intern name))
      in
      Ok (Value.Dict (keys, Value.List (Array.of_list_map entries ~f:snd))))
;;

let check_columns entries =
  let rec check expected = function
    | [] -> Ok ()
    | (name, v) :: rest ->
      (match v with
       | Value.Bytes _ | Guids _ | Strings _ | Col _ | List _ ->
         let length = Value.length v in
         (match expected with
          | Some rows when rows <> length ->
            at (Field name) (error (sprintf "expected %d rows, got %d" rows length))
          | _ -> check (Some length) rest)
       | _ -> at (Field name) (error "expected a vector or list column"))
  in
  check None entries
;;

let table fields =
  let open Result.Let_syntax in
  structure
    fields
    ~read:(fun _ -> function
       | Value.Table columns ->
         let entries =
           Array.to_list columns
           |> List.map ~f:(fun c -> Sym.to_string c.Value.name, c.data)
         in
         let%bind () = check_columns entries in
         entries_map entries
       | _ -> error "expected table")
    ~write:(fun entries ->
      let%map () = check_columns entries in
      Value.table entries)
;;

module Row = struct
  type 'a column =
    { vector : Column.t t
    ; atom : 'a t
    ; create : ?capacity:int -> unit -> Column.t
    ; append : Column.t -> 'a -> unit
    ; cell : Column.t -> int -> 'a
    }

  type 'row writer =
    { append_row : 'row -> unit
    ; finish : unit -> (string * Value.t) list mapping
    }

  type ('row, 'a) fields =
    { names : string list
    ; read_row : Value.t String.Map.t -> (int -> 'a) mapping
    ; writer : int -> 'row writer
    }

  let sym =
    { vector = sym_column
    ; atom = sym
    ; create = Column.sym
    ; append = Column.add_sym
    ; cell = Column.get_sym
    }
  ;;

  let timestamp =
    { vector = timestamp_column
    ; atom = timestamp
    ; create = Column.timestamp
    ; append = Column.add_int64
    ; cell = Column.get_int64
    }
  ;;

  let f64 =
    { vector = f64_column
    ; atom = f64
    ; create = Column.f64
    ; append = Column.add_float
    ; cell = Column.get_float
    }
  ;;

  let map_cell c ~decode ~encode =
    { vector = c.vector
    ; atom = map c.atom ~decode ~encode
    ; create = c.create
    ; append = (fun col x -> c.append col (encode x))
    ; cell = (fun col i -> decode (c.cell col i))
    }
  ;;

  let accept_list c ~null =
    let vector =
      accept_list c.vector (nullable c.atom) ~convert:(fun cells ->
        let column = c.create ~capacity:(Array.length cells) () in
        Array.iter cells ~f:(fun cell ->
          c.append column (Option.value cell ~default:null));
        column)
    in
    { c with vector }
  ;;

  let field name c ~get =
    let column_field = field name c.vector in
    { names = column_field.names
    ; read_row = (fun entries -> Result.map (column_field.read entries) ~f:c.cell)
    ; writer =
        (fun capacity ->
          let column = c.create ~capacity () in
          { append_row = (fun row -> c.append column (get row))
          ; finish = (fun () -> column_field.write column)
          })
    }
  ;;

  let ( let+ ) fields construct =
    { fields with
      read_row =
        (fun entries ->
          Result.map (fields.read_row entries) ~f:(fun read i -> construct (read i)))
    }
  ;;

  let ( and+ ) a b =
    let open Result.Let_syntax in
    { names = a.names @ b.names
    ; read_row =
        (fun entries ->
          let%bind read_a = a.read_row entries in
          let%map read_b = b.read_row entries in
          fun i -> read_a i, read_b i)
    ; writer =
        (fun capacity ->
          let wa = a.writer capacity in
          let wb = b.writer capacity in
          { append_row =
              (fun row ->
                wa.append_row row;
                wb.append_row row)
          ; finish =
              (fun () ->
                let%bind xs = wa.finish () in
                let%map ys = wb.finish () in
                xs @ ys)
          })
    }
  ;;

  let table fields =
    table
      { names = fields.names
      ; read =
          (fun entries ->
            Result.map (fields.read_row entries) ~f:(fun read ->
              let nrows =
                Map.min_elt entries
                |> Option.value_map ~default:0 ~f:(fun (_, v) -> Value.length v)
              in
              List.init nrows ~f:read))
      ; write =
          (fun rows ->
            let writer = fields.writer (List.length rows) in
            List.iter rows ~f:writer.append_row;
            writer.finish ())
      }
  ;;
end
