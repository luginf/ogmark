(* What is put on a page of paper, and the PDF file it is written in. *)

module D = Guitype.Drawing
module Sheet = Pdf.Sheet

let paper : Sheet.paper = { width = 100.; height = 200.; margin = 10. }

let on_sheet ?number drawing =
  Sheet.of_drawing paper ~from:50. ~upto:150.
    ~measure:(fun ~bold:_ ~face:_ ~size:_ _ -> 20.)
    ~number drawing

let box ~top ~bottom : D.rect = { left = 5.; right = 25.; top; bottom }

(* A shape is cut at the page's ends, so that none runs into the margins. *)
let cuts () =
  let shown =
    on_sheet
      [
        D.fill
          (Rgb (Guitype.Color.of_hex 0xff0000))
          (D.rounded (box ~top:40. ~bottom:60.));
        D.fill Document_text (D.rounded (box ~top:0. ~bottom:50.));
        D.fill Document_text (D.rounded (box ~top:150. ~bottom:160.));
      ]
  in
  match shown with
  | [ Code code ] ->
      Alcotest.(check string)
        "up from the paper's foot, in red"
        "q 0 90.00 100.00 100.00 re W n 1.000 0.000 0.000 rg 5.00 200.00 m \
         25.00 200.00 l 25.00 180.00 l 5.00 180.00 l h f Q\n"
        code
  | _ -> Alcotest.failf "%d things" (List.length shown)

let numbers () =
  let words = function
    | Sheet.Words { text; at; _ } -> Some (text, at.x, at.y)
    | Code _ | Show _ | Link _ -> None
  in
  Alcotest.(check (list (triple string (float 0.01) (float 0.01))))
    "in the middle of the foot"
    [ ("7", 40., 5.) ]
    (List.filter_map words (on_sheet ~number:7 []))

(* The rest writes real files, which Haiku's fonts and PDF-Writer do. *)

let letter : Sheet.paper = { width = 612.; height = 792.; margin = 60. }

let rec remove path =
  if Sys.is_directory path then (
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

let in_folder f () =
  if
    not (Sys.file_exists "/boot/system/data/fonts/ttfonts/NotoSans-Regular.ttf")
  then Alcotest.skip ();
  let folder = Filename.temp_dir "markdown" "pdf" in
  Fun.protect ~finally:(fun () -> remove folder) (fun () -> f folder)

let read path = In_channel.with_open_bin path In_channel.input_all

(* Where [part] first is in [text] from [start]. *)
let find ?(start = 0) part text =
  let long = String.length part in
  let rec at i =
    if i + long > String.length text then None
    else if String.equal (String.sub text i long) part then Some i
    else at (i + 1)
  in
  at start

let count part text =
  let rec from start found =
    match find ~start part text with
    | Some at -> from (at + String.length part) (found + 1)
    | None -> found
  in
  from 0 0

(* Each object is where the file's table says, as a reader looks for it: what
   is written in the midst of another breaks one or the other. *)
let check_objects pdf =
  let table =
    match String.split_on_char '\n' pdf |> List.rev with
    | "" :: "%%EOF" :: at :: _ | "%%EOF" :: at :: _ ->
        int_of_string_opt (String.trim at)
    | _ -> None
  in
  match table with
  | None -> Alcotest.fail "the file does not end as a PDF does"
  | Some table -> (
      let lines =
        String.sub pdf table (String.length pdf - table)
        |> String.split_on_char '\n' |> List.map String.trim
      in
      Alcotest.(check (option string))
        "the table" (Some "xref") (List.nth_opt lines 0);
      let used =
        List.filteri (fun i _ -> i >= 2) lines
        |> List.mapi (fun number line -> (number, line))
        |> List.filter_map (fun (number, line) ->
            match String.split_on_char ' ' line with
            | [ at; _; "n" ] ->
                Option.map (fun at -> (number, at)) (int_of_string_opt at)
            | _ -> None)
      in
      Alcotest.(check bool) "has objects" true (List.length used > 5);
      List.iter
        (fun (number, at) ->
          let expected = Printf.sprintf "%d 0 obj" number in
          Alcotest.(check string)
            "an object" expected
            (String.sub pdf at (String.length expected)))
        used;
      (* All but the first begins where another ended, not within it. *)
      match List.sort Int.compare (List.map snd used) with
      | [] -> ()
      | _ :: later ->
          List.iter
            (fun at ->
              Alcotest.(check bool)
                "another ended before it" true
                (String.ends_with ~suffix:"endobj"
                   (String.trim (String.sub pdf (at - 8) 8))))
            later)

let text y text : string D.t =
  D.text Document_text ~size:11. { x = 60.; y } text

let page ?(headings = []) from drawing : Pdf.File.page =
  { from; upto = from +. 600.; headings; drawing }

let writes =
  in_folder (fun folder ->
      let path = Filename.concat folder "notes.pdf" in
      let widths = ref [] in
      let written =
        Pdf.File.save path ~title:"Notes (one)" ~paper:letter
          (fun ~measure ~picture ->
            widths :=
              List.map
                (measure ~bold:false ~face:D.Regular ~size:10.)
                [ ""; "i"; "ii"; "W"; "\u{416}" ];
            Alcotest.(check bool)
              "a picture that is not there" true
              (Option.is_none (picture (Filename.concat folder "cat.png")));
            [
              page 0.
                ~headings:[ { level = 1; title = "One"; top = 10. } ]
                [
                  text 10. "One";
                  D.area
                    { left = 60.; right = 90.; top = 20.; bottom = 30. }
                    "https://a.org/";
                  text 40. "after \u{416} \u{2713} \u{1f600}";
                ];
              page 600.
                ~headings:
                  [
                    { level = 2; title = "Two"; top = 610. };
                    { level = 1; title = "Three"; top = 700. };
                  ]
                [ text 610. "Two"; text 700. "Three" ];
            ])
      in
      Alcotest.(check bool) "written" true (Result.is_ok written);
      (match !widths with
      | [ none; i; ii; w; zhe ] ->
          Alcotest.(check (float 0.)) "nothing" 0. none;
          Alcotest.(check (float 0.001)) "twice" (2. *. i) ii;
          Alcotest.(check bool) "i under W" true (0. < i && i < w && w < 12.);
          Alcotest.(check bool) "not Latin" true (zhe > i)
      | widths -> Alcotest.failf "%d widths" (List.length widths));
      let pdf = read path in
      Alcotest.(check bool)
        "a PDF" true
        (String.starts_with ~prefix:"%PDF-1.7" pdf);
      check_objects pdf;
      let has what times part =
        Alcotest.(check int) what times (count part pdf)
      in
      has "its pages" 1 "/Count 2";
      has "one link" 1 "(https://a.org/)";
      has "bookmarks" 1 "/Type /Outlines";
      has "each on its page" 3 "/XYZ";
      has "one named" 1 "(Three)";
      has "its title" 1 "(Notes \\(one\\))";
      Alcotest.(check (array string))
        "nothing beside it" [| "notes.pdf" |] (Sys.readdir folder))

exception Broken

let keeps_old =
  in_folder (fun folder ->
      let path = Filename.concat folder "notes.pdf" in
      Out_channel.with_open_bin path (fun channel ->
          output_string channel "old");
      Alcotest.check_raises "what broke it" Broken (fun () ->
          ignore
            (Pdf.File.save path ~title:"" ~paper:letter
               (fun ~measure:_ ~picture:_ -> raise Broken)
              : (unit, Pdf.File.error) result));
      Alcotest.(check string) "what was there" "old" (read path);
      Alcotest.(check (array string))
        "no part of one" [| "notes.pdf" |] (Sys.readdir folder);
      let lost = List.fold_left Filename.concat folder [ "no"; "where.pdf" ] in
      match
        Pdf.File.save lost ~title:"" ~paper:letter (fun ~measure:_ ~picture:_ ->
            [ page 0. [] ])
      with
      | Ok () -> Alcotest.fail "written in no folder"
      | Error e ->
          Alcotest.(check string)
            "why" "The file could not be written."
            (Pdf.File.error_to_string e))

let without_fonts () =
  if Sys.file_exists "/boot/system/data/fonts/ttfonts" then Alcotest.skip ();
  match
    Pdf.File.save "/nowhere/notes.pdf" ~title:"" ~paper:letter
      (fun ~measure:_ ~picture:_ -> [])
  with
  | Ok () -> Alcotest.fail "written without a font"
  | Error e ->
      Alcotest.(check string)
        "why" "The system's Noto Sans fonts were not found."
        (Pdf.File.error_to_string e)

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "pdf"
    [
      ( "a sheet",
        [
          case "shapes are cut at its ends" cuts;
          case "its number is at its foot" numbers;
        ] );
      ( "a file",
        [
          case "its pages, links and bookmarks" writes;
          case "one that fails leaves what was there" keeps_old;
          case "no fonts" without_fonts;
        ] );
    ]
