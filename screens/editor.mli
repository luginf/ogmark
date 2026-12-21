(** Markdown's window: one document, read as a page or edited as it is written.
*)

type outside = {
  home : string;
      (** The person's folder, where a document not saved yet is taken to be. *)
  country : unit -> string option;
      (** The person's country, as its ISO 3166 code, which says what paper a
          PDF is on. *)
  quit : unit -> unit;  (** Ends the program. *)
  open_window : string list -> (unit, Guitype.Program.error) result;
      (** Starts the program again, in a window of its own, with the files to
          open. *)
  open_url : string -> (unit, Guitype.Program.error) result;
      (** Opens an address in the program the person prefers for it. *)
  reveal : string -> (unit, Guitype.Files.error) result;
      (** Shows a file in the file manager. *)
  set_type : type_:string -> string -> unit;
      (** Gives a file just made its type, where the system keeps one. *)
  copy : string -> unit;  (** Puts a text on the clipboard. *)
  save_pdf :
    string ->
    title:string ->
    paper:Pdf.Sheet.paper ->
    (measure:Pdf.File.measure ->
    picture:(string -> Guitype.Drawing.picture option) ->
    Pdf.File.page list) ->
    (unit, Pdf.File.error) result;
      (** {!Pdf.File.save}, away from the window's thread, as it takes a while.
          It is asked for one file at a time. *)
}
(** What the window reaches beyond itself, but the documents it reads and
    writes. *)

val markdown : string
(** The type of a Markdown file. *)

val make : outside -> unit -> unit
(** Opens the window, empty; it takes the files the program is given to open. *)
