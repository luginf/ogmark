(** What of a Markdown text is Markdown's own, by the bytes it is at. *)

type mark =
  | Bold
  | Italic
  | Struck
  | Code  (** What a run of text is marked as, between two delimiters. *)

type size = Body | Section  (** A heading's. *) | Title  (** The largest's. *)

type look = {
  size : size;
  bold : bool;
  italic : bool;
  fixed : bool;
  muted : bool;  (** Markdown's own, as a heading's number signs. *)
  link : bool;
}
(** How bytes of the text are shown while it is edited. *)

type span = { from : int; upto : int; look : look }
(** The bytes from [from] up to [upto], without it. *)

val plain : look
(** Words with no mark. *)

val runs : look array -> span list
(** The look of each byte of a text, as spans. *)

val spans : string -> span list
(** The whole text's, in order, each where the last ends. *)

val marked : string -> mark -> from:int -> upto:int -> (span * int) option
(** The innermost run marked so that the selection is in, its delimiters
    included, and how many bytes each delimiter has. *)

val task_at : string -> int -> (string, unit) result
(** [task_at text byte] is the text with the task whose mark is at [byte]
    ticked, or no longer: an error where no task's mark is. *)
