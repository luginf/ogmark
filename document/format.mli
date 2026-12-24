(** What the toolbar does to a text: a tool pressed is a new text, with what is
    selected in it. *)

type t = { text : string; from : int; upto : int }
(** A text and what of it is selected: its bytes from [from] up to [upto], or
    the caret where they are the same. *)

type paragraph = Syntax.paragraph =
  | Text
  | Heading of int  (** From 1 to 6. *)
  | Bullets
  | Numbers
  | Tasks
  | Quote

val mark : syntax:Syntax.t -> Source.mark -> t -> t
(** Marks what is selected, or the word the caret is in, or else puts the caret
    between two delimiters; or takes the mark off it. *)

val is_marked : syntax:Syntax.t -> Source.mark -> t -> bool

val paragraph : syntax:Syntax.t -> t -> paragraph
(** What the first line of the selection is. *)

val make : syntax:Syntax.t -> paragraph -> t -> t
(** Makes each line of the selection a [paragraph], or plain text where the
    first is one already. *)

val link : syntax:Syntax.t -> t -> t
(** What is selected as a link's text, its address selected to be typed. *)

val image : syntax:Syntax.t -> file:string -> t -> t
(** A picture, the selection its description. *)

val table : syntax:Syntax.t -> t -> t
(** A small table after the caret's line, its first heading selected. *)

val entered : syntax:Syntax.t -> before:t -> t -> t
(** [entered ~syntax ~before t] is what Enter, which made [t] of [before],
    leaves: in a list's item, the next one's mark, or, in an empty one, none.
    Any other change is [t] itself. *)
