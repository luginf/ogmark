(* The program: ogmark, on this computer. A document opened in a window that
   has one opens in a window of its own, in a process of its own, as
   StyledEdit's do. *)

open Guitype
module Haiku = Guitype_haiku
module R = Reactive
module Editor = Markdown_screens.Editor

(* The log ogmark writes on, as [ogmark]: Guitype.Log sends it to the
   system's log. *)
let src = Logs.Src.create "ogmark" ~doc:"ogmark, the program"

module L = (val Logs.src_log src : Logs.LOG)

let signature = "application/x-vnd.luginf-ogmark"

module Syntax = Document.Syntax
module Syntaxes = Document.Syntaxes

(* The system takes a file for what it carries, or else for what its contents
   say: any text is plain text, whatever its name. So what is Markdown's or
   another syntax's by its name is told so on the file. *)
let mark syntaxes path =
  match Haiku.File_type.of_file path with
  | Some type_ -> (
      match Syntaxes.of_file syntaxes ~type_ path with
      | Some syntax when not (String.equal type_ syntax.mime) -> (
          match Haiku.File_type.set ~type_:syntax.mime path with
          | Ok () -> ()
          | Error e ->
              L.warn (fun m ->
                  m "a file was not given the type %s: %s" syntax.mime
                    (Haiku.error_to_string e)))
      | Some _ | None -> ())
  | None -> ()

(* The query for the files named as a syntax's are, whatever their case. *)
let named_as_ours syntaxes =
  let letter c =
    match c with
    | 'a' .. 'z' -> Printf.sprintf "[%c%c]" c (Char.uppercase_ascii c)
    | c when c >= '0' && c <= '9' -> String.make 1 c
    | c -> String.make 1 c
  in
  let named extension =
    Printf.sprintf {|(name=="*%s")|}
      (String.concat ""
         (List.map letter (List.of_seq (String.to_seq extension))))
  in
  "("
  ^ String.concat "||"
      (List.concat_map
         (fun (s : Syntax.t) -> List.map named s.extensions)
         syntaxes)
  ^ ")"

let system_folder which =
  match Files.folder which with
  | Ok path -> path
  | Error e ->
      prerr_endline (Files.error_to_string e);
      exit 1

let mark_all syntaxes =
  let seen = Hashtbl.create 64 and found = Eio.Stream.create Int.max_int in
  let paths =
    Haiku.Query.live
      ~volumes:[ system_folder Home ]
      (Const (Some (named_as_ours syntaxes)))
  in
  R.create_effect (fun () ->
      List.iter
        (fun path ->
          if not (Hashtbl.mem seen path) then (
            Hashtbl.add seen path ();
            Eio.Stream.add found path))
        (R.get paths));
  App.fork (fun () ->
      while true do
        mark syntaxes (Eio.Stream.take found);
        Eio.Fiber.yield ()
      done)

let set_type ~type_ path =
  match Haiku.File_type.set ~type_ path with Ok () | Error _ -> ()

(* The folder of the syntaxes a person describes, made with the examples the
   first time. *)
let syntax_folder () =
  let folder = Filename.concat (system_folder Settings) "ogmark_syntaxes" in
  (if not (Sys.file_exists folder) then
     match
       Sys.mkdir folder 0o755;
       List.iter
         (fun (name, text) ->
           Out_channel.with_open_bin (Filename.concat folder name)
             (fun channel -> Out_channel.output_string channel text))
         Syntaxes.examples
     with
     | () -> ()
     | exception Sys_error why ->
         L.warn (fun m -> m "the syntaxes' folder was not made: %s" why));
  folder

(* Run inside [App.main]: the file type is claimed, the query opened and the
   folder found only once the program is the system's. *)
let program ~domains () =
  let syntaxes, wrong = Syntaxes.load (syntax_folder ()) in
  List.iter (fun why -> L.warn (fun m -> m "%s" why)) wrong;
  (* Plain text stays the system's editor's. *)
  let ours =
    List.filter
      (fun (s : Syntax.t) -> not (String.equal s.mime "text/plain"))
      syntaxes
  in
  List.iter
    (fun (syntax : Syntax.t) ->
      match Haiku.File_type.claim syntax.mime ~app:signature with
      | Ok () -> ()
      | Error e ->
          L.warn (fun m ->
              m "the type %s was not claimed: %s" syntax.mime
                (Haiku.error_to_string e)))
    ours;
  let kept, keep = Setting.text "syntax" ~default:Syntaxes.default.name in
  mark_all ours;
  let zoom, keep_zoom = Setting.number "zoom" ~default:1. in
  let margins, keep_margins = Setting.text "margins" ~default:"Normal" in
  let kept_or_warn what = function
    | Ok () -> ()
    | Error e ->
        L.warn (fun m ->
            m "%s was not kept: %s" what (Setting.error_to_string e))
  in
  Editor.make
    {
      home = system_folder Home;
      country = Locale.country;
      quit = App.quit;
      open_window =
        (fun arguments -> Program.start ~arguments Sys.executable_name);
      open_url = Program.open_url;
      reveal = Files.reveal;
      set_type;
      copy = Clipboard.copy;
      syntaxes;
      syntax = (fun () -> Some (R.untrack (fun () -> R.get kept)));
      keep_syntax = (fun name -> kept_or_warn "the syntax" (keep name));
      zoom = (fun () -> R.untrack (fun () -> R.get zoom));
      keep_zoom = (fun z -> kept_or_warn "the text's size" (keep_zoom z));
      margins = (fun () -> R.untrack (fun () -> R.get margins));
      keep_margins =
        (fun name -> kept_or_warn "the margins" (keep_margins name));
      save_pdf =
        (fun path ~title ~paper pages ->
          Eio.Domain_manager.run domains (fun () ->
              Pdf.File.save path ~title ~paper pages));
    }
    ();
  (* A dialog waits, so it is asked once the program runs. *)
  if not (List.is_empty wrong) then
    App.fork (fun () ->
        Dialog.tell ~kind:Stop
          ("A syntax could not be read. " ^ String.concat " " wrong))

let () =
  Log.setup ();
  Eio_main.run @@ fun env ->
  App.main ~id:signature
    ~about:
      {
        name = "ogmark";
        version = Version.number;
        description =
          "Reads and edits Markdown, txt2tags and other plain text documents.\n\
           A fork by luginfo10 of Sente's Markdown.\n\n\
           Its PDF files are written by PDFHummus, \u{a9} 2011\u{2013}2026 Gal \
           Kahana, under the Apache License, version 2.0, with FreeType, \
           libpng, libjpeg and zlib, each under its own licence.";
        maker = "Sente (Markdown)\n    luginfo10 (ogmark)";
        since = 2026;
      }
    (program ~domains:(Eio.Stdenv.domain_mgr env))
