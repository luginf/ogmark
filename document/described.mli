(** A syntax described in a text file, a line a thing of its: see
    [syntaxes/org.syntax]. *)

val of_string : string -> (Syntax.t, string) result
(** What a description's text says, or where and why it is not one. *)
