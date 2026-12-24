(** A page set for a width: where each word, picture and box of it is. *)

type t

type act =
  | Follow of string  (** A link's address. *)
  | Tick of int  (** A task's mark's byte. *)

type target = { word : int option; act : act option }
(** What is under the pointer: a word, by its place on the page, and what
    pressing there does. *)

type measure =
  bold:bool -> face:Guitype.Drawing.face -> size:float -> string -> float

val remembered : measure -> measure
(** [remembered measure] is [measure] of a font without kerning, asked only once
    of each character in a font and size: a text is the sum of its characters.
*)

val set :
  ?tall:float ->
  ?column:float ->
  ?margin:float ->
  measure:measure ->
  picture:(string -> Guitype.Drawing.picture option) ->
  width:float ->
  em:float ->
  Page.block list ->
  t
(** The page in a column no wider than [column] ems, as is read well unless
    given, in the middle of [width], with at least [margin] ems around it.
    [picture] is what is read of a picture by the name the text gives it: one
    not read, or never, shows its description. None is higher than [tall]. *)

val height : t -> float

type heading = { level : int;  (** From 1 to 6. *) title : string; top : float }

val headings : t -> heading list
(** Each heading that says something, in order. *)

val pages : height:float -> t -> (float * float) list
(** Where it is cut into pages no higher than [height], each from its first
    line's top to where the next begins or sooner: between lines and rows, never
    through a picture, or under a heading. At least one. *)

val draw :
  t ->
  seen:Guitype.Drawing.rect ->
  selected:(int * int) option ->
  target Guitype.Drawing.t list
(** What shows of it where it is [seen], the words from one place to another
    selected. *)

val text : t -> int * int -> string
(** The words from one place to another, as they are copied. *)

val all : t -> (int * int) option
(** Every word, if there is any. *)
