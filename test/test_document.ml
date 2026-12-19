module Format = Document.Format
module Source = Document.Source
module History = Document.History
module Page = Document.Page
module File = Document.File
module Layout = Document.Layout

(* A text with what is selected between two bars, or the caret at one. *)
let of_bars s : Format.t =
  match String.split_on_char '$' s with
  | [ a; b ] ->
      let at = String.length a in
      { text = a ^ b; from = at; upto = at }
  | [ a; b; c ] ->
      let from = String.length a in
      { text = a ^ b ^ c; from; upto = from + String.length b }
  | _ -> Alcotest.failf "bars in %S" s

let to_bars ({ text; from; upto } : Format.t) =
  let sub a b = String.sub text a (b - a) in
  let selected = if from = upto then "" else sub from upto ^ "$" in
  sub 0 from ^ "$" ^ selected ^ sub upto (String.length text)

let turns name f before after =
  Alcotest.test_case name `Quick (fun () ->
      Alcotest.(check string) name after (to_bars (f (of_bars before))))

let marks =
  let bold = Format.mark Bold and italic = Format.mark Italic in
  [
    turns "a selection" bold "a $word$ here" "a **$word$** here";
    turns "and back" bold "a **$word$** here" "a $word$ here";
    turns "with its delimiters" bold "a $**word**$ here" "a $word$ here";
    turns "the caret's word" bold "a wo$rd here" "a **wo$rd** here";
    turns "and back from inside" bold "a **wo$rd** here" "a wo$rd here";
    turns "no word" bold "a $ b" "a **$** b";
    turns "an empty text" bold "$" "**$**";
    turns "not the spaces around" bold "a$ word $here" "a **$word$** here";
    turns "bold in italic" bold "*a $word$*" "*a **$word$***";
    turns "italic in bold" italic "**a $word$ b**" "**a *$word$* b**";
    turns "italic off in bold" italic "***wo$rd***" "**wo$rd**";
    turns "letters past ASCII" italic "caf$é" "*caf$é*";
    turns "code" (Format.mark Code) "run $make$ now" "run `$make$` now";
    turns "struck" (Format.mark Struck) "~~no$~~" "no$";
    turns "each line of several" bold "$one\n\ntwo$" "**$one**\n\n**two$**";
    turns "past a list's marks" bold "$- one\n- two$" "- **$one**\n- **two$**";
  ]

let paragraphs =
  let make = Format.make in
  [
    turns "a heading" (make (Heading 2)) "na$me" "## na$me";
    turns "another level" (make (Heading 1)) "## na$me" "# na$me";
    turns "no heading" (make (Heading 2)) "## na$me" "na$me";
    turns "bullets" (make Bullets) "$one\ntwo$" "- $one\n- two$";
    turns "numbers" (make Numbers) "$one\n\ntwo$" "1. $one\n\n2. two$";
    turns "bullets to tasks" (make Tasks) "- on$e" "- [ ] on$e";
    turns "tasks to text" (make Tasks) "- [x] on$e" "on$e";
    turns "indented" (make Bullets) "  on$e" "  - on$e";
    turns "a quote" (make Quote) "on$e" "> on$e";
    turns "an empty line" (make Bullets) "$" "- $";
    turns "the line selected alone" (make Bullets) "$one\n$two" "- $one\n$two";
  ]

let inserted =
  [
    turns "a link of a selection" Format.link "see $here$"
      "see [here]($https://$)";
    turns "a link" Format.link "see $" "see [$text$](https://)";
    turns "a picture" (Format.image ~file:"a b.png") "$" "![](<a b.png>)$";
    turns "a table in an empty text" Format.table "$"
      "| $Heading$ | Heading |\n\
       | ------- | ------- |\n\
       | Cell    | Cell    |\n\n";
    turns "a table after a line" Format.table "o$ne\nnext"
      "one\n\n\
       | $Heading$ | Heading |\n\
       | ------- | ------- |\n\
       | Cell    | Cell    |\n\n\
       next";
  ]

let enter before =
  let f (t : Format.t) =
    let text =
      String.sub t.text 0 t.from ^ "\n"
      ^ String.sub t.text t.from (String.length t.text - t.from)
    in
    Format.entered ~before:t { text; from = t.from + 1; upto = t.from + 1 }
  in
  turns before f before

let entered =
  [
    enter "- one$" "- one\n- $";
    enter "- o$ne" "- o\n- $ne";
    enter "9. one$" "9. one\n10. $";
    enter "- [x] one$" "- [x] one\n- [ ] $";
    enter "  * one$" "  * one\n  * $";
    enter "> one$" "> one\n> $";
    enter "- one\n- $" "- one\n$";
    enter "one$" "one\n$";
    enter "# one$" "# one\n$";
    enter "$- one" "\n$- one";
    enter "$" "\n$";
  ]

(* A text written out with each muted byte as a dot. *)
let muted text =
  String.concat ""
    (List.map
       (fun (s : Source.span) ->
         let shown = String.sub text s.from (s.upto - s.from) in
         if s.look.muted then
           String.map (function '\n' -> '\n' | _ -> '.') shown
         else shown)
       (Source.spans text))

let mutes before after =
  Alcotest.test_case before `Quick (fun () ->
      Alcotest.(check string) before after (muted before))

let sources =
  [
    mutes "# One" "..One";
    mutes "a **b** *c* ~~d~~ `e`" "a ..b.. .c. ..d.. .e.";
    mutes "see [it](http://a)" "see .it...........";
    mutes "- one\n- [x] two" ". one\n. ... two";
    mutes "> one\n> two" "..one\n..two";
    mutes "```ml\nlet a\n```" ".....\nlet a\n...";
    mutes "|a|b|\n|-|-|\n|c|d|" ".a.b.\n.....\n.c.d.";
    mutes "One\n===" "One\n...";
    mutes "" "";
    mutes "***" "...";
  ]

let covers =
  QCheck2.Test.make ~name:"spans cover any text, in order" ~count:500
    QCheck2.Gen.(
      string_size
        ~gen:
          (oneof_list
             [
               '#';
               '*';
               '`';
               '[';
               ']';
               '(';
               ')';
               '-';
               '>';
               '|';
               '~';
               ' ';
               '\n';
               'a';
               '1';
               '.';
             ])
        (int_range 0 60))
    (fun text ->
      let ends =
        List.fold_left
          (fun at (s : Source.span) ->
            if s.from = at && s.upto > at then s.upto else -1)
          0 (Source.spans text)
      in
      ends = String.length text)

let tools_stay_inside =
  QCheck2.Test.make ~name:"a tool's selection is in its text" ~count:1000
    QCheck2.Gen.(
      triple
        (string_size
           ~gen:
             (oneof_list
                [ '#'; '*'; '`'; '-'; '>'; '~'; ' '; '\n'; 'a'; '1'; '.' ])
           (int_range 0 30))
        (int_range 0 30) (int_range 0 30))
    (fun (text, a, b) ->
      let size = String.length text in
      let a = Int.min a size and b = Int.min b size in
      let t : Format.t = { text; from = Int.min a b; upto = Int.max a b } in
      List.for_all
        (fun f ->
          let (made : Format.t) = f t in
          0 <= made.from && made.from <= made.upto
          && made.upto <= String.length made.text)
        (Format.[ link; table; image ~file:"a" ]
        @ List.map Format.mark Source.[ Bold; Italic; Struck; Code ]
        @ List.map Format.make [ Heading 1; Bullets; Numbers; Tasks; Quote ]))

let ticks () =
  let check name expected text at =
    Alcotest.(check (result string unit)) name expected (Source.task_at text at)
  in
  check "ticked" (Ok "- [x] a") "- [ ] a" 3;
  check "and back" (Ok "- [ ] a") "- [x] a" 3;
  check "no task's" (Error ()) "- [ ] a" 4;
  check "past the end" (Error ()) "- [" 3

let at_end text : Format.t =
  let at = String.length text in
  { text; from = at; upto = at }

let undoes () =
  let text history = (History.now history).text in
  let type_ text history = History.typed (at_end text) history in
  let history =
    History.start (at_end "")
    |> type_ "o" |> type_ "on" |> type_ "one" |> type_ "one " |> type_ "one t"
    |> type_ "one tw"
  in
  let undo history = Option.value (History.undo history) ~default:history in
  let redo history = Option.value (History.redo history) ~default:history in
  Alcotest.(check string) "the last word" "one" (text (undo history));
  Alcotest.(check string) "the first" "" (text (undo (undo (undo history))));
  Alcotest.(check bool)
    "no further" true
    (Option.is_none (History.undo (undo (undo (undo history)))));
  Alcotest.(check string) "again" "one tw" (text (redo (undo history)));
  Alcotest.(check bool)
    "nothing again once typed" true
    (Option.is_none (History.redo (type_ "x" (undo history))))

let pages () =
  let page =
    Page.of_string "# A\n\n- [x] b\n\n| c |\n|--:|\n| d |\n\n![e](f.png)"
  in
  (match page with
  | [
   Heading (1, [ Words (_, "A") ]);
   List
     [
       {
         mark = Task { ticked = true; at = 8 };
         blocks = [ Paragraph [ Words (_, "b") ] ];
       };
     ];
   Table
     {
       aligns = [ Right ];
       heads = [ [ Words (_, "c") ] ];
       rows = [ [ [ Words (_, "d") ] ] ];
     };
   Paragraph [ Picture { file = "f.png"; description = "e" } ];
  ] ->
      ()
  | _ -> Alcotest.fail "not the page written");
  Alcotest.(check (list string)) "its pictures" [ "f.png" ] (Page.pictures page);
  Alcotest.(check int) "its words" 4 (Page.words page);
  Alcotest.(check int)
    "a word of two styles is one" 2
    (Page.words (Page.of_string "o**n**e two"))

let kept () =
  let check name bytes =
    Alcotest.(check (option string))
      name (Some bytes)
      (Option.map
         (fun (file : File.t) -> File.to_bytes file)
         (Result.to_option (File.of_bytes bytes)))
  in
  let text bytes =
    Result.map (fun (file : File.t) -> file.text) (File.of_bytes bytes)
  in
  List.iter (check "as it was")
    [ ""; "a\nb"; "a\r\nb\r\n"; "a\r\nb\n"; "\xef\xbb\xbfa\r\nb" ];
  Alcotest.(check bool)
    "lines end one way" true
    (text "\xef\xbb\xbfa\r\nb" = Ok "a\nb");
  Alcotest.(check bool)
    "no text" true
    (Result.is_error (text "a\000b") && Result.is_error (text "\xff\xfe"))

(* A letter is half as wide as its size. *)
let measure ~bold:_ ~face:_ ~size text =
  Float.of_int (String.length text) *. size /. 2.

let set ?(width = 400.) text =
  Layout.set ~measure
    ~picture:(fun _ -> None)
    ~width ~em:10. (Page.of_string text)

let copied text =
  let page = set text in
  Option.fold (Layout.all page) ~none:"" ~some:(Layout.text page)

let copies () =
  let check = Alcotest.(check string) in
  check "words" "one two, three" (copied "one **two**, *three*");
  check "paragraphs" "one\n\ntwo" (copied "one\n\ntwo");
  check "a line's wrap" "one two" (copied "one\ntwo");
  check "code's lines" "a\n  b\n\nc" (copied "```\na\n  b\n\nc\n```");
  check "nothing" "" (copied "");
  Alcotest.(check bool)
    "a word wider than the page is whole" true
    (String.equal (String.make 300 'a') (copied (String.make 300 'a')))

(* Two words of code are drawn as one text, its space as wide as code's. *)
let spaces () =
  let measure ~bold ~(face : Guitype.Drawing.face) ~size text =
    let wide = match face with Fixed -> 2. | Regular | Italic -> 1. in
    wide *. measure ~bold ~face ~size text
  in
  let layout =
    Layout.set ~measure
      ~picture:(fun _ -> None)
      ~width:400. ~em:10. (Page.of_string "`a b` c")
  in
  let lefts =
    List.filter_map
      (fun (shape : Layout.target Guitype.Drawing.t) ->
        match shape with
        | Area (frame, { word = Some i; _ }) -> Some (i, frame.left)
        | Area (_, { word = None; _ }) | Shape _ -> None)
      (Layout.draw layout ~selected:None
         ~seen:{ left = 0.; right = 400.; top = 0.; bottom = 1000. })
  in
  let between = function Some a, Some b -> Some (b -. a) | _ -> None in
  Alcotest.(check (option (float 0.01)))
    "the code, its space and one after" (Some 35.)
    (between (List.assoc_opt 0 lefts, List.assoc_opt 2 lefts))

let wraps () =
  let words = String.concat " " (List.init 60 (fun _ -> "word")) in
  Alcotest.(check bool)
    "narrower is taller" true
    (Layout.height (set ~width:150. words)
    > Layout.height (set ~width:500. words));
  Alcotest.(check bool)
    "even with no room" true
    (Layout.height (set ~width:1. words) > 0.)

(* Cut where it says: each line whole on one page, in order. *)
let cuts () =
  let text =
    "# One\n\n" ^ String.concat "\n\n" (List.init 40 (fun _ -> "some words"))
  in
  let page = set ~width:500. text in
  let height = 200. in
  let pages = Layout.pages ~height page in
  Alcotest.(check bool) "several" true (List.length pages > 3);
  List.iter
    (fun (from, upto) ->
      Alcotest.(check bool) "fits" true (upto -. from <= height))
    pages;
  let seen (from, upto) =
    Layout.draw page ~selected:None
      ~seen:{ left = 0.; right = 500.; top = from +. 0.5; bottom = upto -. 0.5 }
    |> List.filter_map (function
      | Guitype.Drawing.Shape (Text { text; _ }) -> Some text
      | Shape _ | Area _ -> None)
  in
  Alcotest.(check (list string))
    "every line once"
    ("One" :: List.init 40 (fun _ -> "some words"))
    (List.concat_map seen pages);
  Alcotest.(check int)
    "an empty one" 1
    (List.length (Layout.pages ~height (set ~width:500. "")))

(* A heading at a page's end goes over with what is under it. *)
let holds () =
  let page = set ~width:500. "one\n\ntwo\n\n# Three\n\nfour" in
  let tops =
    List.filter_map
      (function
        | Guitype.Drawing.Shape (Text { text; at; _ }) -> Some (text, at.y)
        | Shape _ | Area _ -> None)
      (Layout.draw page ~selected:None
         ~seen:{ left = 0.; right = 500.; top = 0.; bottom = 1000. })
  in
  match (List.assoc_opt "one" tops, List.assoc_opt "Three" tops) with
  | Some first, Some heading -> (
      let height = heading -. first +. 20. in
      match Layout.pages ~height page with
      | [ (_, upto); (from, _) ] ->
          Alcotest.(check bool) "before it" true (upto < heading);
          Alcotest.(check bool) "from it" true (from < heading)
      | pages -> Alcotest.failf "%d pages" (List.length pages))
  | _ -> Alcotest.fail "no heading"

let outlines () =
  let page =
    set ~width:500. "# One *two*\n\ntext\n\n### `Three`\n\n#\n\n> ## Four"
  in
  let headings = Layout.headings page in
  Alcotest.(check (list (pair int string)))
    "in order"
    [ (1, "One two"); (3, "Three"); (2, "Four") ]
    (List.map
       (fun ({ level; title; _ } : Layout.heading) -> (level, title))
       headings);
  let tops = List.map (fun ({ top; _ } : Layout.heading) -> top) headings in
  Alcotest.(check bool)
    "downwards" true
    (List.equal Float.equal tops (List.sort_uniq Float.compare tops))

(* Paper's points are from its bottom up, and its ink is black. *)
let sheets () =
  let paper : Pdf.Sheet.paper = { width = 100.; height = 200.; margin = 10. } in
  let drawn =
    Pdf.Sheet.of_drawing paper ~from:50. ~upto:150.
      ~measure:(fun ~bold:_ ~face:_ ~size:_ _ -> 20.)
      ~number:None
      [
        Guitype.Drawing.text ~align:Right Document_text ~size:10.
          { x = 60.; y = 60. } "in";
        Guitype.Drawing.text Document_text ~size:10. { x = 0.; y = 160. } "out";
        Guitype.Drawing.area
          { left = 0.; top = 60.; right = 5.; bottom = 70. }
          "https://haiku-os.org";
      ]
  in
  match drawn with
  | [ Words { text; at; color; _ }; Link (_, frame) ] ->
      Alcotest.(check string) "what is on it" "in" text;
      Alcotest.(check int) "black" 0 color;
      Alcotest.(check (float 0.01)) "right" 40. at.x;
      Alcotest.(check (float 0.01)) "up" 176.43 at.y;
      Alcotest.(check (float 0.01)) "a link" 180. frame.top
  | drawn -> Alcotest.failf "%d things" (List.length drawn)

let named () =
  List.iter
    (fun (type_, path, expected) ->
      Alcotest.(check bool)
        (type_ ^ " " ^ path)
        expected
        (Document.File.is_markdown ~type_ path))
    [
      ("text/plain", "/boot/home/notes.md", true);
      ("text/plain", "/boot/home/NOTES.MD", true);
      ("text/plain", "/boot/home/notes.markdown", true);
      ("text/html", "/boot/home/README.md", true);
      ("text/markdown", "/boot/home/notes.md", true);
      ("text/plain", "/boot/home/notes", false);
      ("text/plain", "/boot/home/notes.txt", false);
      ("text/plain", "/boot/home/folder.md/notes", false);
      ("application/x-vnd.sente-game", "/boot/home/Sonic.md", false);
      ("application/octet-stream", "/boot/home/Sonic.md", false);
    ]

let () =
  Alcotest.run "document"
    [
      ("marks", marks);
      ("paragraphs", paragraphs);
      ("inserted", inserted);
      ("enter", entered);
      ( "source",
        sources
        @ [
            QCheck_alcotest.to_alcotest covers;
            Alcotest.test_case "a task" `Quick ticks;
          ] );
      ("tools", [ QCheck_alcotest.to_alcotest tools_stay_inside ]);
      ("history", [ Alcotest.test_case "undo" `Quick undoes ]);
      ( "page",
        [
          Alcotest.test_case "what it says" `Quick pages;
          Alcotest.test_case "a file" `Quick kept;
          Alcotest.test_case "a file of ours" `Quick named;
          Alcotest.test_case "copied" `Quick copies;
          Alcotest.test_case "wrapped" `Quick wraps;
          Alcotest.test_case "code's spaces" `Quick spaces;
          Alcotest.test_case "cut into pages" `Quick cuts;
          Alcotest.test_case "a heading with its text" `Quick holds;
          Alcotest.test_case "its headings" `Quick outlines;
          Alcotest.test_case "on paper" `Quick sheets;
        ] );
    ]
