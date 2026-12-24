(** The syntaxes a document may be written in: those of the program, and those a
    person describes in files. *)

val builtin : Syntax.t list
val default : Syntax.t

val examples : (string * string) list
(** The descriptions that come with the program, each with its file's name. *)

val load : string -> Syntax.t list * string list
(** [load folder] is {!builtin} and, after them, the syntax of each [.syntax]
    file of [folder], in their names' order; and what is wrong with each file
    that gives none. A folder that is not there has no file. *)

val of_path : Syntax.t list -> string -> Syntax.t option
(** The one a file of this name is written in, by its extension. *)

val named : Syntax.t list -> string -> Syntax.t option

val of_file : Syntax.t list -> type_:string -> string -> Syntax.t option
(** [of_file all ~type_ path] is {!of_path} of a file the system takes for
    [type_], where it is one of text: a Mega Drive game is named [.md] too. *)
