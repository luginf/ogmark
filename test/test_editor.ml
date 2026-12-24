(* A document's window used as a person would: its files in a folder of the
   test's own, and what it reaches outside itself only noted. *)

module Headless = Guitype.Headless
module Editor = Markdown_screens.Editor

type pdf = {
  path : string;
  title : string;
  paper : Pdf.Sheet.paper;
  pages : Pdf.File.page list;
}

type t = {
  screen : Headless.t;
  folder : string;
  asked : string list ref;  (** What was asked outside, newest first. *)
  exported : pdf list ref;
  fails : bool ref;  (** Whether what is asked outside fails. *)
  syntax : string option ref;  (** The syntax kept from one run to the next. *)
  writing : unit Eio.Promise.t ref;  (** A PDF is written once it is kept. *)
}

let rec remove path =
  if Sys.is_directory path then (
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

(* Every character is half as wide as it is high, and a picture square. *)
let save_pdf ~fails ~exported ~writing path ~title ~paper pages =
  let measure ~bold:_ ~face:_ ~size text =
    Float.of_int (String.length text) *. size /. 2.
  and picture file =
    if Sys.file_exists file then
      Some
        ({ file; kept = 0.; width = 40.; height = 40. }
          : Guitype.Drawing.picture)
    else None
  in
  Eio.Promise.await !writing;
  if !fails then Error `File
  else
    let pages = pages ~measure ~picture in
    exported := { path; title; paper; pages } :: !exported;
    Ok ()

let test ?country ?syntax name f =
  Alcotest.test_case name `Quick (fun () ->
      Eio_main.run @@ fun _env ->
      let folder = Filename.temp_dir "markdown" "editor" in
      Fun.protect ~finally:(fun () -> remove folder) @@ fun () ->
      let asked = ref [] and exported = ref [] and fails = ref false in
      let writing = ref (Eio.Promise.create_resolved ()) in
      let syntax = ref syntax in
      let syntaxes =
        List.iter
          (fun (name, text) ->
            Out_channel.with_open_bin (Filename.concat folder name)
              (fun channel -> output_string channel text))
          Document.Syntaxes.examples;
        fst (Document.Syntaxes.load folder)
      in
      let ask what = asked := what :: !asked in
      let launch what =
        ask what;
        if !fails then Error (`Launch "no memory") else Ok ()
      in
      Headless.run
        (Editor.make
           {
             home = folder;
             country = (fun () -> country);
             quit = (fun () -> ask "quit");
             open_window =
               (fun files -> launch (String.concat " " ("window" :: files)));
             open_url = (fun address -> launch ("open " ^ address));
             reveal =
               (fun path ->
                 ask ("reveal " ^ path);
                 if !fails then Error (`Storage "no window") else Ok ());
             set_type = (fun ~type_ path -> ask (type_ ^ " " ^ path));
             copy = (fun text -> ask ("copy " ^ text));
             syntaxes;
             syntax = (fun () -> !syntax);
             keep_syntax = (fun name -> syntax := Some name);
             zoom = (fun () -> 1.);
             keep_zoom = (fun z -> ask (Printf.sprintf "zoom %g" z));
             margins = (fun () -> "Normal");
             keep_margins = (fun name -> ask ("margins " ^ name));
             save_pdf = save_pdf ~fails ~exported ~writing;
           })
        (fun screen ->
          f { screen; folder; asked; exported; fails; syntax; writing }))

let count part text =
  let long = String.length part in
  let rec from at found =
    if at + long > String.length text then found
    else if String.equal (String.sub text at long) part then
      from (at + long) (found + 1)
    else from (at + 1) found
  in
  from 0 0

let has t text = count text (Headless.screen t.screen) > 0

let shows t text =
  if not (has t text) then
    Alcotest.failf "%S is not in:\n%s" text (Headless.screen t.screen)

let hides t text =
  if has t text then
    Alcotest.failf "%S is in:\n%s" text (Headless.screen t.screen)

(* What was asked outside since this was last called. *)
let asks t what expected =
  let asked = List.rev !(t.asked) in
  t.asked := [];
  Alcotest.(check (list string)) what expected asked

let file t name = Filename.concat t.folder name

let put path contents =
  Out_channel.with_open_bin path (fun channel -> output_string channel contents)

let holds path expected =
  Alcotest.(check string)
    (Filename.basename path) expected
    (In_channel.with_open_bin path In_channel.input_all)

let press t = Headless.press t.screen
let write t = Headless.write t.screen
let choose t = Headless.choose_files t.screen
let close t title = Headless.close t.screen title

let open_files t paths =
  press t "Open…";
  choose t paths

(* A file of the folder's with those contents, opened. *)
let opened t name contents =
  let path = file t name in
  put path contents;
  open_files t [ path ];
  path

let edit t text =
  press t "Edit";
  write t text

(* Presses a word of the page and lets it go. *)
let click t word =
  press t word;
  Headless.point_at t.screen Released ~x:0. ~y:0.

let starts =
  test "a new document is empty, to be written" (fun t ->
      shows t {|window "Untitled"|};
      shows t "text area";
      shows t "0 words, 0 characters";
      shows t {|item "Undo" disabled|};
      write t "One wörd";
      shows t {|window "• Untitled"|};
      shows t "2 words, 8 characters";
      write t "";
      shows t {|window "Untitled"|};
      press t "New";
      asks t "another window" [ "window" ])

let opens =
  test "a document opens as a page, others in windows of their own" (fun t ->
      press t "Open…";
      shows t {|panel "Open"|};
      choose t [];
      shows t {|window "Untitled"|};
      let notes = file t "notes.md" and more = file t "more.md" in
      put notes "# Title\n\nSome **bold** words.\n";
      put more "more";
      open_files t [ notes; more ];
      shows t {|window "notes.md"|};
      shows t {|canvas "Title Some bold words."|};
      hides t "text area";
      shows t "4 words, 30 characters";
      shows t {|item "Save" disabled|};
      shows t {|item "Bold" disabled|};
      asks t "the second in a window" [ "window " ^ more ];
      open_files t [ more ];
      shows t {|window "notes.md"|};
      asks t "as this one has one" [ "window " ^ more ];
      t.fails := true;
      press t "New";
      shows t "the program could not start: no memory")

let keeps_written =
  test "what is being written is not replaced by a file opened" (fun t ->
      write t "mine";
      let path = opened t "notes.md" "theirs" in
      shows t {|text area "mine"|};
      asks t "it has a window" [ "window " ^ path ])

let refuses =
  test "a file that cannot be read is said, and changes nothing" (fun t ->
      let refused name why =
        open_files t [ file t name ];
        shows t ("“" ^ name ^ "” could not be opened. ");
        shows t why;
        press t "OK";
        shows t {|window "Untitled"|};
        shows t "0 words, 0 characters"
      in
      put (file t "latin.md") "caf\xe9";
      put (file t "game.md") "SEGA\000\001";
      Sys.mkdir (file t "folder.md") 0o755;
      refused "latin.md" "It is not a text file.";
      refused "game.md" "It is not a text file.";
      refused "missing.md" "No such file or directory";
      refused "folder.md" "directory";
      holds (file t "latin.md") "caf\xe9";
      ignore (opened t "notes.md" "words" : string);
      shows t {|window "notes.md"|})

let saves =
  test "a document is saved as its file has it" (fun t ->
      let path = opened t "notes.md" "\xef\xbb\xbfone\r\ntwo\r\n" in
      press t "Edit";
      shows t "text area \"one\ntwo\n\"";
      write t "one\ntwo\nthree\n";
      shows t {|window "• notes.md"|};
      holds path "\xef\xbb\xbfone\r\ntwo\r\n";
      press t "Save";
      holds path "\xef\xbb\xbfone\r\ntwo\r\nthree\r\n";
      shows t {|window "notes.md"|};
      shows t {|item "Save" disabled|};
      write t "four";
      press t "Save";
      hides t "alert";
      holds path "\xef\xbb\xbffour";
      asks t "its type is its own" [])

let saves_new =
  test "a new document is saved where it is said" (fun t ->
      write t "words";
      press t "Save…";
      shows t {|panel "Save as"|};
      choose t [];
      shows t {|window "• Untitled"|};
      let path = file t "new.md" in
      press t "Save…";
      choose t [ path ];
      holds path "words";
      shows t {|window "new.md"|};
      asks t "it is Markdown's" [ "text/markdown " ^ path ];
      write t "more words";
      press t "Save";
      hides t "panel";
      holds path "more words")

let saves_as =
  test "Save as leaves the first file as it was" (fun t ->
      let first = opened t "first.md" "first" in
      edit t "second";
      let second = file t "second.md" in
      press t "Save as…";
      choose t [ second ];
      holds first "first";
      holds second "second";
      shows t {|window "second.md"|};
      write t "third";
      press t "Save";
      holds first "first";
      holds second "third")

let fails_to_save =
  test "a save that fails is said, and the text kept" (fun t ->
      let folder = file t "gone" in
      Sys.mkdir folder 0o755;
      let path = Filename.concat folder "notes.md" in
      put path "old";
      open_files t [ path ];
      edit t "new";
      remove folder;
      press t "Save";
      shows t "“notes.md” could not be saved. ";
      shows t "No such file or directory";
      press t "OK";
      shows t {|window "• notes.md"|};
      shows t {|text area "new"|};
      (* It may go elsewhere, but not over a folder. *)
      let taken = file t "taken.md" and free = file t "free.md" in
      Sys.mkdir taken 0o755;
      press t "Save as…";
      choose t [ taken ];
      shows t "“taken.md” could not be saved. ";
      press t "OK";
      shows t {|window "• notes.md"|};
      press t "Save as…";
      choose t [ free ];
      holds free "new";
      shows t {|window "free.md"|})

(* As a disk with no room for the new text: where it is first written whole
   there is a folder. *)
let no_room =
  test "a text there is no room for leaves the file as it was" (fun t ->
      let path = opened t "notes.md" "old" in
      let beside = file t ".notes.md.saving" in
      Sys.mkdir beside 0o755;
      edit t "new";
      press t "Save";
      shows t "“notes.md” could not be saved. ";
      press t "OK";
      holds path "old";
      shows t {|window "• notes.md"|};
      Sys.rmdir beside;
      press t "Save";
      hides t "alert";
      holds path "new";
      Alcotest.(check bool) "nothing beside it" false (Sys.file_exists beside))

let refuses_to_write =
  test "a file that may only be read keeps what it has" (fun t ->
      let path = opened t "notes.md" "old" in
      Unix.chmod path 0o444;
      (* Haiku's one user may write any file. *)
      if Unix.geteuid () = 0 then Alcotest.skip ();
      edit t "new";
      press t "Save";
      shows t "“notes.md” could not be saved. ";
      shows t "Permission denied";
      press t "OK";
      holds path "old";
      shows t {|window "• notes.md"|};
      close t "• notes.md";
      shows t "Save the changes to “notes.md”?";
      asks t "nothing ended" [])

let closes =
  test "unsaved text is asked about before the window closes" (fun t ->
      close t "Untitled";
      asks t "nothing to lose" [ "quit" ];
      let path = opened t "notes.md" "old" in
      close t "notes.md";
      asks t "nothing changed" [ "quit" ];
      edit t "new";
      close t "• notes.md";
      shows t "Save the changes to “notes.md”?";
      asks t "nothing yet" [];
      press t "Cancel";
      hides t "alert";
      asks t "it stays" [];
      shows t {|text area "new"|};
      close t "• notes.md";
      press t "Don't save";
      asks t "it goes" [ "quit" ];
      holds path "old")

let closes_new =
  test "a new document is closed only once it is saved" (fun t ->
      write t "words";
      let close_saving () =
        close t "• Untitled";
        (* The menu's is "Save…" until there is a file. *)
        press t "Save"
      in
      close_saving ();
      shows t {|panel "Save as"|};
      choose t [];
      asks t "no place was chosen" [];
      close_saving ();
      choose t [ t.folder ];
      shows t "could not be saved";
      press t "OK";
      asks t "it was not saved" [];
      shows t {|text area "words"|};
      let path = file t "new.md" in
      close_saving ();
      choose t [ path ];
      holds path "words";
      asks t "saved, then ended" [ "text/markdown " ^ path; "quit" ])

(* As another program writes the file, later. *)
let written_by_another path contents =
  put path contents;
  Unix.utimes path 2e9 2e9

let changed_by_another =
  test "what another program wrote is replaced only if asked" (fun t ->
      let path = opened t "notes.md" "old" in
      edit t "mine";
      written_by_another path "theirs";
      press t "Save";
      shows t "“notes.md” was changed by another program since it was opened.";
      press t "Cancel";
      holds path "theirs";
      shows t {|window "• notes.md"|};
      press t "Save";
      (* Unchanged, the menu's Save is disabled, and the alert's is pressed. *)
      write t "old";
      press t "Save";
      holds path "old";
      write t "mine";
      press t "Save";
      hides t "alert";
      holds path "mine")

let removed_by_another =
  test "a file removed meanwhile is written again" (fun t ->
      let path = opened t "notes.md" "old" in
      edit t "mine";
      Sys.remove path;
      press t "Save";
      hides t "alert";
      holds path "mine";
      asks t "a file like any new one" [ "text/markdown " ^ path ])

let formats =
  test "tools change the text, and undo takes it back" (fun t ->
      Headless.write t.screen ~from:0 ~upto:4 "some words";
      press t "Bold";
      shows t {|text area "**some** words"|};
      press t "Heading 2";
      shows t {|text area "## **some** words"|};
      shows t "> Heading 2";
      press t "Heading 2";
      shows t {|text area "## **some** words"|};
      Headless.select t.screen "Text";
      shows t {|text area "**some** words"|};
      press t "Undo";
      press t "Undo";
      press t "Undo";
      shows t {|text area "some words"|};
      press t "Redo";
      shows t {|text area "**some** words"|};
      write t "- one";
      write t "- one\n";
      shows t "text area \"- one\n- \"")

let inserts_images =
  test "an image is named from beside the document" (fun t ->
      let inserts file expected =
        press t "Image…";
        shows t {|panel "Choose an image"|};
        choose t [ file ];
        shows t (Printf.sprintf "](%s)" expected);
        write t ""
      in
      let picture = file t "pictures/cat.png" in
      inserts picture picture;
      ignore (opened t "notes.md" "" : string);
      press t "Edit";
      inserts picture "pictures/cat.png";
      inserts "/elsewhere/cat.png" "/elsewhere/cat.png";
      press t "Image…";
      choose t [];
      shows t "0 words, 0 characters")

let follows =
  test "a link opens what it may, and shows the rest" (fun t ->
      put (file t "a b.md") "";
      put (file t "run.sh") "";
      ignore
        (opened t "notes.md"
           "[web](https://a.org/) [beside](a%20b.md#part) [program](run.sh) \
            [lost](lost.md) [here](#part) text"
          : string);
      click t "web";
      asks t "in the browser" [ "open https://a.org/" ];
      click t "beside";
      asks t "in Markdown" [ "window " ^ file t "a b.md" ];
      click t "program";
      asks t "never started" [ "reveal " ^ file t "run.sh" ];
      click t "here";
      click t "text";
      asks t "nowhere" [];
      hides t "alert";
      click t "lost";
      shows t "There is no “lost.md”.";
      press t "OK";
      t.fails := true;
      click t "web";
      shows t "the program could not start: no memory";
      press t "OK";
      click t "program";
      shows t "the file system: no window")

let ticks =
  test "a task ticked on the page is saved" (fun t ->
      let path = opened t "notes.md" "- [ ] task\n" in
      let rec over x y =
        if y > 200. then Alcotest.fail "no mark was hit"
        else (
          Headless.point_at t.screen Pressed ~x ~y;
          Headless.point_at t.screen Released ~x ~y;
          let now = In_channel.with_open_bin path In_channel.input_all in
          if String.equal now "- [ ] task\n" then
            if x > 100. then over 0. (y +. 4.) else over (x +. 4.) y
          else (x, y))
      in
      let x, y = over 0. 0. in
      holds path "- [x] task\n";
      shows t {|window "notes.md"|};
      edit t "- [x] task, changed\n";
      press t "Read";
      Headless.point_at t.screen Pressed ~x ~y;
      Headless.point_at t.screen Released ~x ~y;
      (* What else is unsaved waits for Save. *)
      holds path "- [x] task\n";
      press t "Edit";
      shows t "text area \"- [ ] task, changed\n\"")

let copies =
  test "a page's words are copied" (fun t ->
      ignore
        (opened t "notes.md" "**one** two [three](https://a.org/)\n" : string);
      press t "Copy";
      asks t "nothing selected" [];
      press t "Select all";
      press t "Copy";
      asks t "all of it" [ "copy one two three" ];
      click t "one";
      press t "Copy";
      asks t "nothing any more" [])

let selects =
  test "words are selected by dragging over them" (fun t ->
      ignore (opened t "notes.md" "one **two** three\n" : string);
      press t "two";
      (* Over the whole page, so last over its last word. *)
      for y = 0 to 50 do
        for x = 0 to 50 do
          Headless.point_at t.screen Dragged
            ~x:(Float.of_int (4 * x))
            ~y:(Float.of_int (4 * y))
        done
      done;
      Headless.point_at t.screen Released ~x:0. ~y:0.;
      press t "Copy";
      asks t "from where it was pressed" [ "copy two three" ];
      press t "Edit";
      write t "one two three four";
      press t "Read";
      press t "Copy";
      asks t "not once the page is another" [])

let export t path =
  press t "Export as PDF…";
  shows t {|panel "Export as PDF"|};
  choose t [ path ];
  match !(t.exported) with
  | pdf :: _ -> pdf
  | [] -> Alcotest.failf "nothing was exported:\n%s" (Headless.screen t.screen)

(* What each page has on it, put on paper. *)
let on_paper { paper; pages; _ } =
  List.map
    (fun ({ from; upto; drawing; _ } : Pdf.File.page) ->
      Pdf.Sheet.of_drawing paper ~from ~upto
        ~measure:(fun ~bold:_ ~face:_ ~size:_ _ -> 0.)
        ~number:None drawing)
    pages

let words pdf =
  List.map
    (List.filter_map (function
      | Pdf.Sheet.Words { text; _ } -> Some text
      | Code _ | Show _ | Link _ -> None))
    (on_paper pdf)

let exports =
  test "a page is exported with its links, pictures and headings" (fun t ->
      put (file t "cat.png") "";
      let path =
        opened t "notes.md"
          "# One\n\n\
           [web](https://a.org/é?q=%20) [beside](other.md)\n\n\
           ![a cat](cat.png)\n\n\
           ## Two\n\n\
           end\n"
      in
      let to_ = file t "notes.pdf" in
      let pdf = export t to_ in
      Alcotest.(check string) "where" to_ pdf.path;
      Alcotest.(check string) "its title" "notes" pdf.title;
      Alcotest.(check (list (list string)))
        "what it says"
        [ [ "One"; "web"; "beside"; "Two"; "end" ] ]
        (words pdf);
      let things = List.concat (on_paper pdf) in
      Alcotest.(check (list string))
        "the web's links alone, in ASCII"
        [ "https://a.org/%C3%A9?q=%20" ]
        (List.filter_map
           (function
             | Pdf.Sheet.Link (address, _) -> Some address
             | Code _ | Words _ | Show _ -> None)
           things);
      Alcotest.(check (list (pair string (float 0.01))))
        "the picture, smaller than on a screen"
        [ (file t "cat.png", 30.) ]
        (List.filter_map
           (function
             | Pdf.Sheet.Show { file; frame } ->
                 Some (file, frame.right -. frame.left)
             | Code _ | Words _ | Link _ -> None)
           things);
      Alcotest.(check (list (pair int string)))
        "its headings"
        [ (1, "One"); (2, "Two") ]
        (List.concat_map
           (fun (page : Pdf.File.page) ->
             List.map
               (fun ({ level; title; _ } : Pdf.File.heading) -> (level, title))
               page.headings)
           pdf.pages);
      asks t "its type" [ "application/pdf " ^ to_ ];
      hides t "alert";
      shows t {|window "notes.md"|};
      Alcotest.(check bool) "the document stays" true (Sys.file_exists path))

let exports_unsaved =
  test "what is exported is what is written, every line once" (fun t ->
      let lines = List.init 200 (fun i -> Printf.sprintf "line%d" i) in
      write t ("# First\n\n" ^ String.concat "\n\n" lines ^ "\n\n# Last\n");
      let pdf = export t (file t "long.pdf") in
      Alcotest.(check string) "its title" "Untitled" pdf.title;
      Alcotest.(check bool) "several pages" true (List.length pdf.pages > 3);
      Alcotest.(check (list string))
        "in order"
        (("First" :: lines) @ [ "Last" ])
        (List.concat (words pdf));
      List.iter
        (fun ({ from; upto; _ } : Pdf.File.page) ->
          Alcotest.(check bool)
            "each fits" true
            (upto -. from <= Pdf.Sheet.room pdf.paper))
        pdf.pages;
      let titles at =
        Option.map
          (fun (page : Pdf.File.page) ->
            List.map
              (fun ({ title; _ } : Pdf.File.heading) -> title)
              page.headings)
          (List.nth_opt pdf.pages at)
      in
      Alcotest.(check (option (list string)))
        "a heading is on its page" (Some [ "First" ]) (titles 0);
      Alcotest.(check (option (list string)))
        "the last on the last" (Some [ "Last" ])
        (titles (List.length pdf.pages - 1));
      shows t {|window "• Untitled"|})

let exports_once =
  test "the window answers while a PDF is written, one at a time" (fun t ->
      ignore (opened t "notes.md" "one\n" : string);
      let written, finish = Eio.Promise.create () in
      t.writing := written;
      press t "Export as PDF…";
      choose t [ file t "notes.pdf" ];
      press t "Edit";
      write t "two";
      press t "Read";
      shows t "two";
      shows t {|item "Export as PDF…" disabled|};
      Eio.Promise.resolve finish ();
      Headless.settle t.screen;
      Alcotest.(check int) "written once" 1 (List.length !(t.exported));
      press t "Export as PDF…";
      shows t {|panel "Export as PDF"|})

let exports_nothing =
  test "an export that fails is said" (fun t ->
      write t "words";
      press t "Export as PDF…";
      choose t [];
      asks t "no place was chosen" [];
      t.fails := true;
      press t "Export as PDF…";
      choose t [ file t "words.pdf" ];
      shows t
        "“words.pdf” could not be exported. The file could not be written.";
      press t "OK";
      asks t "nothing was made" [];
      shows t {|text area "words"|})

let paper ?country name expected =
  test ?country name (fun t ->
      let pdf = export t (file t "empty.pdf") in
      Alcotest.(check (pair (float 0.) (float 0.)))
        "its size" expected
        (pdf.paper.width, pdf.paper.height);
      Alcotest.(check int) "one page" 1 (List.length pdf.pages))

let opens_t2t =
  test "a txt2tags file is read and written as one" (fun t ->
      let path =
        opened t "notes.t2t" "\n= Title =\n% hidden\nSome **bold** //words//\n"
      in
      shows t {|canvas "Title Some bold words"|};
      hides t "hidden";
      press t "Edit";
      shows t "% hidden";
      shows t {|item "Task list" disabled|};
      write t "other";
      press t "Save";
      holds path "other";
      asks t "nothing else" [])

let saves_new_t2t =
  test ~syntax:"txt2tags" "a new document is in the syntax last chosen"
    (fun t ->
      write t "words";
      press t "Save…";
      let path = file t "new.t2t" in
      choose t [ path ];
      holds path "words";
      asks t "it is txt2tags'" [ "text/x-txt2tags " ^ path ])

let choose_syntax t name = Headless.select t.screen name

let switches =
  test "the syntax is chosen, the text read anew and left as it is" (fun t ->
      write t "% note\n\ntext";
      press t "Read";
      shows t {|canvas "% note text"|};
      choose_syntax t "txt2tags";
      shows t {|canvas "text"|};
      choose_syntax t "Markdown";
      shows t {|canvas "% note text"|};
      choose_syntax t "txt2tags";
      Alcotest.(check (option string)) "kept" (Some "txt2tags") !(t.syntax))

let keeps_syntax =
  test "saving keeps the syntax chosen for a file" (fun t ->
      let path = opened t "notes.md" "old" in
      press t "Edit";
      choose_syntax t "txt2tags";
      write t "\n% hidden\n\ntext";
      press t "Save";
      holds path "\n% hidden\n\ntext";
      press t "Read";
      shows t {|canvas "text"|})

let opens_described =
  test "a syntax of a file's is read, written and remembered" (fun t ->
      let path =
        opened t "notes.org" "* Title\n# hidden\nSome *bold* words\n"
      in
      shows t {|canvas "Title Some bold words"|};
      press t "Edit";
      shows t {|item "Task list"|};
      choose_syntax t "Typst";
      shows t {|item "Task list" disabled|};
      shows t {|item "Table" disabled|};
      choose_syntax t "DokuWiki";
      Alcotest.(check (option string)) "kept" (Some "DokuWiki") !(t.syntax);
      holds path "* Title\n# hidden\nSome *bold* words\n")

let starts_described =
  test ~syntax:"Org" "a new document is in a file's syntax, last chosen"
    (fun t ->
      write t "words";
      press t "Save…";
      let path = file t "new.org" in
      choose t [ path ];
      asks t "it is Org's" [ "text/x-org " ^ path ])

let resizes =
  test "the page's text and margins are changed, and kept" (fun t ->
      write t "words";
      shows t {|item "Larger text" disabled|};
      press t "Read";
      press t "Larger text";
      press t "Larger text";
      press t "Smaller text";
      press t "Normal text size";
      Headless.select t.screen "Wide";
      asks t "each is kept"
        [ "zoom 1.15"; "zoom 1.3"; "zoom 1.15"; "zoom 1"; "margins Wide" ])

let () =
  Alcotest.run "editor"
    [
      ("opening", [ starts; opens; keeps_written; refuses ]);
      ( "saving",
        [ saves; saves_new; saves_as; fails_to_save; no_room; refuses_to_write ]
      );
      ("closing", [ closes; closes_new ]);
      ("another program", [ changed_by_another; removed_by_another ]);
      ("writing", [ formats; inserts_images ]);
      ("reading", [ follows; ticks; copies; selects; resizes ]);
      ( "syntaxes",
        [
          opens_t2t;
          saves_new_t2t;
          switches;
          keeps_syntax;
          opens_described;
          starts_described;
        ] );
      ( "PDF",
        [
          exports;
          exports_unsaved;
          exports_once;
          exports_nothing;
          paper "A4 where no country is known" (595., 842.);
          paper ~country:"GB" "A4 in Britain" (595., 842.);
          paper ~country:"US" "Letter in the United States" (612., 792.);
        ] );
    ]
