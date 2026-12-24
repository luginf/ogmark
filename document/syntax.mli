(** A way of writing a document: what reads it, and what the toolbar writes in
    it. Markdown is {!Markdown.syntax}, txt2tags {!Txt2tags.syntax}. *)

type paragraph =
  | Text
  | Heading of int  (** From 1. *)
  | Bullets
  | Numbers
  | Tasks
  | Quote

type line = {
  indent : int;  (** How many blank bytes start it. *)
  kind : paragraph;
  content : int;  (** The byte its words start at, past its mark. *)
  close : int;  (** The byte they end at, where a closing mark starts. *)
  closed : int;  (** The byte past that mark: [close] where there is none. *)
}
(** A line of the text, as what its marks make it. *)

type t = {
  name : string;  (** As the menu shows it. *)
  extensions : string list;  (** Of its files, in lower case, with their dot. *)
  mime : string;  (** The type its files are given. *)
  page : string -> Page.block list;  (** What a text says. *)
  spans : string -> Source.span list;  (** As {!Source.spans}. *)
  marked :
    string ->
    Source.mark ->
    from:int ->
    upto:int ->
    (Source.span * int * int) option;
      (** As {!Source.marked}, with how many bytes open and close it. *)
  task_at : string -> int -> (string, unit) result;
      (** As {!Source.task_at}. *)
  delimiter : Source.mark -> (string * string) option;
      (** What is put before and after a run, if it can be marked so. *)
  line : string -> int -> int -> line;
      (** [line text at ends] is the line from [at] up to [ends]. *)
  prefix : paragraph -> int -> string * string;
      (** What is put before and after a line to make it a paragraph, which is
          at a place among those made with it, from 0. *)
  next_marker : paragraph -> string -> string option;
      (** [next_marker kind marker] is the mark of the item after the one of
          [marker], if Enter starts one. *)
  list_end : string;  (** What Enter on an empty item leaves to end a list. *)
  offers : paragraph -> bool;  (** Whether a line can be made one. *)
  link : (shown:string -> address:string -> string * int * int) option;
      (** A link, and where in it what is shown and the address start. *)
  image : (description:string -> file:string -> string) option;
  table : (string * int) option;
      (** A small table, and where its first heading, [Heading], starts. *)
}
