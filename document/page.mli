(** A Markdown text as what it says, to be set on a page. *)

type style = {
  bold : bool;
  italic : bool;
  code : bool;
  struck : bool;
  underline : bool;
  link : string option;
}

type inline =
  | Words of style * string
  | Break  (** A new line within its paragraph. *)
  | Picture of { file : string; description : string }

type mark =
  | Bullet
  | Number of int
  | Task of { ticked : bool; at : int }  (** Its mark's byte in the text. *)

type align = Left | Center | Right

type block =
  | Heading of int * inline list  (** From 1 to 6. *)
  | Paragraph of inline list
  | Code of string
  | Quote of block list
  | List of item list
  | Table of {
      aligns : align list;
      heads : inline list list;
      rows : inline list list list;
    }
  | Rule

and item = { mark : mark; blocks : block list }

val plain : style
(** Words with no mark. *)

val of_string : string -> block list

val text : inline list -> string
(** What it says on one line, a picture as its description. *)

val words : block list -> int
(** How many words it has. *)

val pictures : block list -> string list
(** The file of each picture, as the text names it. *)
