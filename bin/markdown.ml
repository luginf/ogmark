(* The program: Markdown, on this computer. A document opened in a window that
   has one opens in a window of its own, in a process of its own, as
   StyledEdit's do. *)

open Guitype
module Haiku = Guitype_haiku
module R = Reactive
module Editor = Markdown_screens.Editor

(* The log Markdown writes on, as [markdown]: Guitype.Log sends it to the
   system's log. *)
let src = Logs.Src.create "markdown" ~doc:"Markdown, the program"

module L = (val Logs.src_log src : Logs.LOG)

let signature = "application/x-vnd.sente-markdown"
let markdown = Editor.markdown

(* The system takes a file for what it carries, or else for what its contents
   say: any text is plain text, whatever its name. So what is Markdown's by
   its name is told so on the file. *)
let mark path =
  match Haiku.File_type.of_file path with
  | Some type_
    when (not (String.equal type_ markdown))
         && Document.File.is_markdown ~type_ path -> (
      match Haiku.File_type.set ~type_:markdown path with
      | Ok () -> ()
      | Error e ->
          L.warn (fun m ->
              m "a file was not given the type %s: %s" markdown
                (Haiku.error_to_string e)))
  | Some _ | None -> ()

let system_folder which =
  match Files.folder which with
  | Ok path -> path
  | Error e ->
      prerr_endline (Files.error_to_string e);
      exit 1

let mark_all () =
  let seen = Hashtbl.create 64 and found = Eio.Stream.create Int.max_int in
  let paths =
    Haiku.Query.live
      ~volumes:[ system_folder Home ]
      (Const
         (Some
            {|((name=="*.[mM][dD]")||(name=="*.[mM][aA][rR][kK][dD][oO][wW][nN]"))|}))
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
        mark (Eio.Stream.take found);
        Eio.Fiber.yield ()
      done)

let set_type ~type_ path =
  match Haiku.File_type.set ~type_ path with Ok () | Error _ -> ()

(* Run inside [App.main]: the file type is claimed, the query opened and the
   folder found only once the program is the system's. *)
let program ~domains () =
  (match Haiku.File_type.claim markdown ~app:signature with
  | Ok () -> ()
  | Error e ->
      L.warn (fun m ->
          m "the type %s was not claimed: %s" markdown (Haiku.error_to_string e)));
  mark_all ();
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
      save_pdf =
        (fun path ~title ~paper pages ->
          Eio.Domain_manager.run domains (fun () ->
              Pdf.File.save path ~title ~paper pages));
    }
    ()

let () =
  Log.setup ();
  Eio_main.run @@ fun env ->
  App.main ~id:signature
    ~about:
      {
        name = "Markdown";
        version = Version.number;
        description =
          "Reads and edits Markdown files.\n\n\
           Its PDF files are written by PDFHummus, \u{a9} 2011\u{2013}2026 Gal \
           Kahana, under the Apache License, version 2.0, with FreeType, \
           libpng, libjpeg and zlib, each under its own licence.";
        maker = "Sente";
        since = 2026;
      }
    (program ~domains:(Eio.Stdenv.domain_mgr env))
