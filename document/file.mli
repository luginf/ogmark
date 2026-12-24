(** A document's file: its text, and how the file had it written, so that it is
    written so again. *)

type t = {
  text : string;  (** Its lines ending in a newline alone. *)
  returns : bool;  (** Each line of the file ends as Windows's do. *)
  marked : bool;  (** The file starts with the mark of UTF-8. *)
}

val empty : t

val of_bytes : string -> (t, [> `Not_text ]) result
(** A file's bytes, unless they are not text in UTF-8. *)

val to_bytes : t -> string

val write : string -> string -> (unit, [> `File of string ]) result
(** [write path bytes] puts [bytes] in the file, in place, so that what Tracker
    keeps on it stays. They are written whole beside it first: a disk with no
    room for them leaves the file as it was. *)
