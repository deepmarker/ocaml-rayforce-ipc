(** Bidirectional descriptions of application payloads carried by {!Value}. *)

type 'a t
type 'a fields
type error

val error_to_string : error -> string
val decode : 'a t -> Value.t -> ('a, error) result
val encode : 'a t -> 'a -> (Value.t, error) result

(** Custom representation or compatibility rules. Errors are relative to the
    value being processed. *)
val make
  :  decode:(Value.t -> ('a, string) result)
  -> encode:('a -> (Value.t, string) result)
  -> 'a t

val map : 'a t -> decode:('a -> 'b) -> encode:('b -> 'a) -> 'b t
val value : Value.t t
val sym : Sym.t t
val string : string t
val bool : bool t
val i64 : int64 t
val f64 : float t
val timestamp : int64 t

(** Recognize explicit null and the atom null flag. Use [is_sentinel] for
    type-specific null sentinels. [null] selects the encoding of [None]. *)
val nullable : ?is_sentinel:(Value.t -> bool) -> ?null:Value.t -> 'a t -> 'a option t

val list : 'a t -> 'a array t

(** Also accept a mixed list when decoding. Encoding uses the primary
    codec's representation. *)
val accept_list : 'a t -> 'b t -> convert:('b array -> 'a) -> 'a t

(** These codecs validate the vector tag and return the original buffer. *)
val sym_column : Column.t t

val timestamp_column : Column.t t
val f64_column : Column.t t
val field : string -> 'a t -> 'a fields
val both : 'a fields -> 'b fields -> ('a * 'b) fields
val map_fields : 'a fields -> decode:('a -> 'b) -> encode:('b -> 'a) -> 'b fields

(** Symbol keys with list values or a symbol vector. Rejects unknown, missing
    and duplicate keys. Encoding uses a symbol vector and a list. *)
val dict : 'a fields -> 'a t

(** All declared columns are required. Extra columns are accepted when
    decoding. Both directions check for duplicate names and ragged columns. *)
val table : 'a fields -> 'a t

(** Describe a columnar table as an OCaml list of records. *)
module Row : sig
  type 'a column
  type ('row, 'a) fields

  val sym : Sym.t column
  val timestamp : int64 column
  val f64 : float column
  val map_cell : 'a column -> decode:('a -> 'b) -> encode:('b -> 'a) -> 'b column

  (** Also read mixed lists, replacing explicit nulls with [null]. The
      encoder writes a native vector. *)
  val accept_list : 'a column -> null:'a -> 'a column

  (** [get] projects a cell from an outgoing row. Use [let+] and [and+]
      to construct incoming rows from their cells. *)
  val field : string -> 'a column -> get:('row -> 'a) -> ('row, 'a) fields

  val ( let+ ) : ('row, 'a) fields -> ('a -> 'b) -> ('row, 'b) fields
  val ( and+ ) : ('row, 'a) fields -> ('row, 'b) fields -> ('row, 'a * 'b) fields

  (** The table has the declared native column types even for an empty list.
      Decoding uses the same table validation as {!table}. *)
  val table : ('row, 'row) fields -> 'row list t
end
