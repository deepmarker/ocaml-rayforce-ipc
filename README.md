# rayforce-ipc

RayforceDB's IPC protocol in OCaml, written against the wire format rather
than against `librayforce`. No C stubs, no embedded VM, no symbol table
shared with a server, and nothing in the process that cares which thread it
runs on.

```ocaml
let conn = Rayforce_ipc.Conn.connect ~timeout_ms:5000 "127.0.0.1" 5010 in
let batch =
  Rayforce_ipc.Value.table
    [ "ts_evt", Value.timestamps ts
    ; "instrument", Value.syms instruments
    ; "px", Value.ints px
    ]
in
Rayforce_ipc.Conn.send_async conn (List [| Sym (Sym.intern "upd"); Sym (Sym.intern "depth"); batch |])
```

## What is here

| Module | What it is |
|---|---|
| `Sym` | Local intern table. A symbol travels as a string, so an id is ours alone — it exists so a column holds one int per row. |
| `Value` | The value model, sized and filled straight into an `Iobuf`. A numeric, bool or symbol vector is a `Col`: a flat `Bigstring` at the type's own width, outside the OCaml heap. |
| `Codec` | Bidirectional descriptions of typed application payloads over `Value.t`. |
| `Wire` | The 16-byte frame header, and the delta+RLE decoder for a compressed frame. |
| `Conn` | A blocking client: connect, handshake, `send_async`, `send_sync`. |
| `Rayforce_ipc_async.Conn` | The same, on the Async scheduler (package `rayforce-ipc-async`). A send hands the frame to the writer and returns, so a slow server backs up in a buffer rather than stalling the caller; and it satisfies `Persistent_connection_kernel.Closable`. |
| `Rayforce_ipc_server.Server` | The other end, on Async (package `rayforce-ipc-server`): accepts connections, does the handshake and optional credentials, and hands each async/sync frame to your handlers. |
| `Timestamp` | Checked conversion between Core Unix time and Rayforce's 2000-01-01 epoch. |
| `Timespan` | Checked conversion between signed int64 nanoseconds and Core `Time_ns.Span`. |

## The format

Wire version 4, as of rayforce v3.0.2. Version 4 adds the error message to an
error record (code, one length byte, message); a peer on version 3 is refused
at the handshake, as the server itself refuses it. The authority is
`src/store/serde.{h,c}` and `src/core/ipc.{h,c}` in the rayforce tree.

- **Handshake** — the client sends `{4, caps}`; the server answers
  `{version, auth_required | shared_caps}` (auth in the low nibble, the
  capabilities both sides have in the high one), and if it asked for
  credentials, one length byte plus `user:password\0` and a one-byte
  verdict. Both clients here ask for `0x20`, errors with their trace.
- **Frame** — `prefix 0xcefadefa`, version, flags, endian, message type,
  and an `i64` payload length. The payload is native-endian, and a peer
  whose byte order differs refuses the frame rather than reading columns
  backwards.
- **Values** — a vector is `type, attrs, i64 length, payload`; an atom is
  `type, flags, value` with the type negated. A table is a symbol vector of
  column names followed by a list of columns.
- **Errors** are `type, code(7), flags(1), msg_len(1), msg`. To a client
  that asked for `0x20`, a server raising inside a function sets flag
  `0x01` and appends its frames, innermost first: a count (at most 18), then
  per entry a kind and `file_len(2) file line(4) col(4)` for a frame, or
  `n(4)` for `{more: n}` (past the 16-frame cap) and `{hidden: n}` (a `-U`
  server's own code). They decode into `Value.Error`'s `trace`, what
  rayforce's `try` calls `remote`. The server here writes them only to a
  client that asked; an older client gets the record byte for byte as
  before. As of rayforce `ecd8bbd6d` (#1933); no wire-version bump.
- **Symbols** are NUL-terminated strings on the wire. The id a server hands
  out indexes its own intern table, which is why `Sym` can keep its own and
  why two processes need no coordination to agree on a name.
- **Compression** is a per-frame, sender-side decision with nothing to
  negotiate, so this client never compresses and always decompresses.
  Rayforce never compresses to a loopback or UNIX-domain peer anyway.

A wire-version bump is a connect-time error here, not a silent
misparse — the handshake compares versions before anything is sent.

## Which client

`rayforce-ipc-async` in any program that already runs Async, which is the
one to reach for: a blocking write to a server that has stopped draining
stalls whatever thread called it, and in a feed that means the ingest
loop. The blocking `Conn` stays for programs with no scheduler. Both speak
the same format and share the encoder.

## Tests

`dune runtest` runs the round-trip tests, and then the one that matters:
`test_live.ml` against a real `rayforce -p <port>`, reading every encoded
value back through rayforce's own evaluator. It needs `rayforce` on PATH.

## Exact timestamps and timespans

`Value.Timespan` and `Value.timespans` / `Column.timespan` carry signed int64 nanoseconds using
Rayforce tag 16. `Column.timespan` supports the reusable column-builder path
with `Column.add_int64`. No epoch offset is applied to spans. Raw values retain
the entire engine range; `INT64_MIN` denotes null.

Use `Timestamp.of_time_ns_int64` and `Timestamp.to_time_ns_int64` when bridging
Core time and wire timestamps. The checked constructor returns an error for
null or values outside Core's signed 63-bit range. `Timespan.of_span` and
`Timespan.to_span` do the equivalent span conversion without an epoch offset.
No floating-point conversion is involved. The existing int timestamp helpers
remain available but now raise rather than wrap for an unrepresentable value.
Contemporary timestamps are unchanged; historical Core times can have a
Rayforce epoch offset too negative for an OCaml int.

The temporal tests cover raw atoms/vectors, empty and nullable columns,
nanosecond precision above 2^53, Core conversion limits and both overflow
regressions. The live tests verify timespan values against a real engine
through both blocking and Async clients.

## Async query cancellation

`Rayforce_ipc_async.Conn.cancel_and_close` sends Rayforce's POSIX TCP urgent
cancel byte and tears down the connection, discarding unsent buffered output.
The urgent send runs through Async's managed nonblocking file-descriptor API;
ordinary connections, I/O and cleanup remain on Async. A failed send is
returned as an error but does not skip cleanup. Repeated calls after closure
are harmless. The blocking client API is unchanged.

Cancellation is best effort: socket acceptance of the byte does not acknowledge
server interruption, and the engine's urgent-data mechanism is POSIX-specific.
The connection is deliberately not reusable: reply frames have no request IDs,
and neither a late reply nor a queued urgent byte may affect a subsequent call.
Reconnect for later work. Closing alone does not guarantee engine interruption.

The dedicated Async live test starts a query that writes a readiness marker
and loops indefinitely, cancels it, and verifies that another connection then
gets a prompt result. It also checks idle-connection isolation, idempotent
teardown and cancellation with buffered output. The workbench separately
checks urgent-byte delivery for user cancellation and request deadlines.

## Protocol value coverage

The client supports Rayforce's serializable primitive atoms and vectors,
including i16, i32, date, time, f32 and GUID, as well as lists, tables,
dictionaries, lambdas and named builtins. `Float32` and `Float32s` hold raw
IEEE-754 bits; GUIDs hold exactly 16 bytes each. `Atom_flags (flags, value)`
preserves atom flags, including the typed-null bit and quoted-symbol bit;
ordinary atoms with zero flags retain their original constructors. Sending a
flagged atom asks Rayforce to apply its own typed-null semantics, which can
canonicalize the payload. Vector nulls use the engine's per-type sentinels.
The client uses TCP and does not negotiate shared-memory or RDMA transports.
Index objects are not serializable by Rayforce and are not supported here.

Every i64, f64, timespan, timestamp, bool, sym, i16, i32, date, time and f32
vector is a `Value.Col`, whether decoded off the wire or written as a literal
(`Value.ints`, `Value.syms`, `Value.float32s`, ...): a flat `Bigstring` at the
type's own width, filled or written by one blit, read with the `Column.get_*`
accessors. A producer accumulating rows uses `Column` directly and skips the
array. f32 cells are their IEEE-754 bits (`get_float32_bits`), so a NaN
payload survives exactly; `get_float32` converts. Only guid and string
vectors are still OCaml arrays.

## Server

`Rayforce_ipc_server.Server.create` listens, performs the version handshake
(asking for credentials only if `~authenticate` is given) and serves each
connection strictly in order, since frames carry no request ids. `on_async`
handles fire-and-forget frames; `on_sync` computes the response, and an
exception from it, or an undecodable sync payload, is answered with a
Rayforce error value instead of dropping the connection. `Peer.push` sends
a value to a client as an async frame. A bad frame header, another wire
version or a stray response frame closes only that connection.
`test/test_server.ml` runs it against the Async client over loopback.

### Server performance

Measured against rayfall's own client over loopback TCP (the client's
`transport 'tcp`; two rayforce processes on one host otherwise move to
shared memory, which this library does not implement):

| Round trip | rayforce server | this server |
|---|---|---|
| small sync call | ~8.5 µs | ~8.5 µs (one `read`, `writev`, `epoll_wait` each) |
| 48 KB table echoed | 34 µs | 31 µs |
| 240 KB table echoed | 122 µs | 250 µs, 129 µs with the GC setting below |
| 1.2 MB table echoed | 482 µs | 1849 µs, 1048 µs with the setting |

Each decoded frame allocates its columns as Bigarrays, which the OCaml GC
counts as external memory and answers by marking more often. That is
negligible up to a few tens of kilobytes a frame and roughly doubles the
cost at hundreds. A process serving batches of that size should raise the
custom-block ratio, from its binary and not from this library, since the
setting is process-wide:

```ocaml
Gc.tune ~custom_major_ratio:1000 ()
(* or OCAMLRUNPARAM=M=1000 *)
```

An echo is the worst case, as it also pays to encode what it decoded. Multi-megabyte
bulk transfers stay 2x or more behind the C server even with the setting;
fixing that means reusing column buffers across frames, which is not done.

## Inspecting dynamic payloads

Use `Value.symbol_dict` to build a symbol-keyed dictionary and
`Value.symbol_dict_find` to read a field directly from a dictionary.
The lookup accepts mixed lists and homogeneous vectors and materializes
only the selected value. For a table, `Value.column` selects a named
column and `Value.as_column` checks its tag and returns its existing
buffer. `Value.is_explicit_null` checks the wire null marker and atom flag.
An application can use `Value.unflag` to inspect the atom payload and
apply its own rules for sentinels.

## Typed application payloads

`Codec` describes how an OCaml value maps to a Rayforce `Value.t`. The
same description can encode an outgoing payload and decode an incoming one.

```ocaml
open Rayforce_ipc

let listing =
  let open Codec in
  let symbol = map sym ~decode:Sym.to_string ~encode:Sym.intern in
  dict (both (field "venue" symbol) (field "symbol" symbol))

let encode_listing ~venue ~symbol = Codec.encode listing (venue, symbol)
let decode_listing value = Codec.decode listing value
```

Use `Codec.error_to_string` to report the field or list index where a
payload fails validation. Use `nullable` for explicitly nullable values
and supply a sentinel predicate where the application uses one. Required
fields report an error when absent.

For a table, combine named column codecs with `Codec.table`. The
typed vector codecs validate the tag and return the original `Column.t`
buffer. Table codecs check column lengths and accept additional columns
when reading.

Use `Codec.Row.table` when the OCaml representation is a list of records.
Each field declares its wire column, a record getter for encoding and a
binding for the record constructor when decoding.

```ocaml
type trade = { ts : int64; price : float }

let trades =
  let open Rayforce_ipc.Codec.Row in
  table
    (let+ ts = field "ts" timestamp ~get:(fun row -> row.ts)
     and+ price = field "price" f64 ~get:(fun row -> row.price) in
     { ts; price })
```

Encoding builds native columns in one pass over the rows and writes the
declared column types for an empty list. Use `Row.accept_list` to accept a
mixed-list column with an explicit replacement for null cells.
