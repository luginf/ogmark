module Format = Document.Format
module Source = Document.Source
module History = Document.History
module Page = Document.Page
module File = Document.File
module Layout = Document.Layout

let syntax = Document.Markdown.syntax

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
  let bold = Format.mark ~syntax Bold and italic = Format.mark ~syntax Italic in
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
    turns "code" (Format.mark ~syntax Code) "run $make$ now" "run `$make$` now";
    turns "struck" (Format.mark ~syntax Struck) "~~no$~~" "no$";
    turns "each line of several" bold "$one\n\ntwo$" "**$one**\n\n**two$**";
    turns "past a list's marks" bold "$- one\n- two$" "- **$one**\n- **two$**";
  ]

let paragraphs =
  let make = Format.make ~syntax in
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
    turns "a link of a selection" (Format.link ~syntax) "see $here$"
      "see [here]($https://$)";
    turns "a link" (Format.link ~syntax) "see $" "see [$text$](https://)";
    turns "a picture"
      (Format.image ~syntax ~file:"a b.png")
      "$" "![](<a b.png>)$";
    turns "a table in an empty text" (Format.table ~syntax) "$"
      "| $Heading$ | Heading |\n\
       | ------- | ------- |\n\
       | Cell    | Cell    |\n\n";
    turns "a table after a line" (Format.table ~syntax) "o$ne\nnext"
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
    Format.entered ~syntax ~before:t
      { text; from = t.from + 1; upto = t.from + 1 }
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
        ([
           Format.link ~syntax;
           Format.table ~syntax;
           Format.image ~syntax ~file:"a";
         ]
        @ List.map (Format.mark ~syntax) Source.[ Bold; Italic; Struck; Code ]
        @ List.map (Format.make ~syntax)
            [ Heading 1; Bullets; Numbers; Tasks; Quote ]))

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
        (Option.is_some
           (Document.Syntaxes.of_file Document.Syntaxes.builtin ~type_ path)))
    [
      ("text/plain", "/boot/home/notes.md", true);
      ("text/plain", "/boot/home/NOTES.MD", true);
      ("text/plain", "/boot/home/notes.markdown", true);
      ("text/html", "/boot/home/README.md", true);
      ("text/markdown", "/boot/home/notes.md", true);
      ("text/plain", "/boot/home/notes.t2t", true);
      ("text/plain", "/boot/home/notes", false);
      ("text/plain", "/boot/home/notes.txt", true);
      ("text/plain", "/boot/home/folder.md/notes", false);
      ("application/x-vnd.sente-game", "/boot/home/Sonic.md", false);
      ("application/octet-stream", "/boot/home/Sonic.md", false);
    ]

(* txt2tags *)

module T2t = Document.Txt2tags

let t2t = T2t.syntax

let t2t_tools =
  let mark = Format.mark ~syntax:t2t and make = Format.make ~syntax:t2t in
  [
    turns "bold" (mark Bold) "a $word$ here" "a **$word$** here";
    turns "italic and back, in the header" (mark Italic) "a //wo$rd// here"
      "a wo$rd here";
    turns "code" (mark Code) "$make$" "``$make$``";
    turns "a title" (make (Heading 2)) "na$me" "== na$me ==";
    turns "another level" (make (Heading 1)) "== na$me ==" "= na$me =";
    turns "no title" (make (Heading 2)) "== na$me ==" "na$me";
    turns "a title's label kept" (make (Heading 1)) "\n== na$me ==[l]"
      "\n= na$me =[l]";
    turns "an empty title" (make (Heading 1)) "$" "= $ =";
    turns "and none again" (make (Heading 1)) "= $ =" "$";
    turns "numbers" (make Numbers) "$one\ntwo$" "+ $one\n+ two$";
    turns "a quote" (make Quote) "on$e" "\ton$e";
    turns "bold in a title" (mark Bold) "= a $word$ =" "= a **$word$** =";
    turns "a link" (Format.link ~syntax:t2t) "see $here$"
      "see [here $https://$]";
    turns "a picture"
      (Format.image ~syntax:t2t ~file:"a b.png")
      "$" "[a%20b.png]$";
    turns "a table" (Format.table ~syntax:t2t) "$"
      "|| $Heading$ | Heading |\n| Cell    | Cell    |\n\n";
  ]

let t2t_entered =
  let enter (t : Format.t) =
    let text =
      String.sub t.text 0 t.from ^ "\n"
      ^ String.sub t.text t.from (String.length t.text - t.from)
    in
    Format.entered ~syntax:t2t ~before:t
      { text; from = t.from + 1; upto = t.from + 1 }
  in
  [
    turns "a numbered item" enter "+ one$" "+ one\n+ $";
    turns "out of a list" enter "- one\n- $" "- one\n\n\n$";
    turns "quoted" enter "\ta$" "\ta\n\t$";
    turns "after a title" enter "\n= one$ =" "\n= one =\n$";
    turns "within a title" enter "\n= on$e =\nx" "\n= one =\n$\nx";
  ]

(* A block in a few characters, to compare what a text says. *)
let rec shape (b : Page.block) =
  let words inlines =
    String.concat ""
      (List.map
         (function
           | Page.Words (style, text) ->
               let mark on sign text =
                 if on then sign ^ text ^ sign else text
               in
               let text = mark style.bold "*" text in
               let text = mark style.italic "/" text in
               let text = mark style.underline "_" text in
               let text = mark style.struck "~" text in
               let text = mark style.code "`" text in
               Option.fold style.link ~none:text ~some:(fun address ->
                   "<" ^ text ^ " " ^ address ^ ">")
           | Break -> "\\"
           | Picture { file; description = _ } -> "!" ^ file)
         inlines)
  in
  let all blocks = String.concat " " (List.map shape blocks) in
  match b with
  | Heading (level, inlines) ->
      "H" ^ Int.to_string level ^ "(" ^ words inlines ^ ")"
  | Paragraph inlines -> "P(" ^ words inlines ^ ")"
  | Code text -> "C(" ^ text ^ ")"
  | Quote inside -> "Q(" ^ all inside ^ ")"
  | List items ->
      "L("
      ^ String.concat ","
          (List.map
             (fun (item : Page.item) ->
               (match item.mark with
                 | Bullet -> "-"
                 | Number n -> Int.to_string n
                 | Task _ -> "?")
               ^ all item.blocks)
             items)
      ^ ")"
  | Table { aligns; heads; rows } ->
      let row cells = String.concat "|" (List.map words cells) in
      "T("
      ^ String.concat ""
          (List.map
             (function Page.Left -> "l" | Center -> "c" | Right -> "r")
             aligns)
      ^ " [" ^ row heads ^ "] "
      ^ String.concat ";" (List.map row rows)
      ^ ")"
  | Rule -> "R"

let says name text expected =
  Alcotest.test_case name `Quick (fun () ->
      Alcotest.(check string)
        name expected
        (String.concat " " (List.map shape (t2t.page text))))

let remembers () =
  let asked = ref 0 in
  let measure =
    Document.Layout.remembered (fun ~bold:_ ~face:_ ~size text ->
        incr asked;
        size *. Float.of_int (String.length text))
  in
  let width ~size text = measure ~bold:false ~face:Regular ~size text in
  List.iter
    (fun (size, text, expected) ->
      Alcotest.(check (float 0.)) text expected (width ~size text))
    [ (2., "ab", 4.); (2., "ba", 4.); (3., "ab", 6.); (2., "éé", 8.) ];
  Alcotest.(check int) "asked" 5 !asked

let comments =
  let reads name text expected =
    Alcotest.test_case name `Quick (fun () ->
        Alcotest.(check string)
          name expected
          (String.concat " " (List.map shape (Page.of_string text))))
  in
  [
    reads "a comment is not shown" "<!-- a\nb -->\n\nc <!-- d --> e" "P(c  e)";
    reads "what is beside it is" "<!-- a --> <hr> <!-- b -->" "C(<hr>)";
    reads "one never closed is shown" "<!-- a\n\nb" "C(<!-- a\n\nb)";
  ]

let plain_pages =
  let reads name text expected =
    Alcotest.test_case name `Quick (fun () ->
        Alcotest.(check string)
          name expected
          (String.concat " " (List.map shape (Document.Plain.syntax.page text))))
  in
  [
    reads "marks are words" "# a\n\n  **b**  c\n" "C(# a\n\n  **b**  c)";
    reads "nothing" "" "";
  ]

let t2t_pages =
  [
    says "no header" "T **x**\nAuthor\nDate\nbody" "P(T *x* Author Date body)";
    says "comments" "\none\n% two\nthree\n%%%\nfour\n%%%\n%!target: html"
      "P(one three)";
    says "not comments" "\n100% sure\n  % indented\n%%date"
      "P(100% sure % indented %%date)";
    says "comments that look like macros" "\nx\n%%TODO y\n%%dates" "P(x)";
    says "accented labels" "\n= A =[été]" "H1(A)";
    says "prose in brackets" "\n[le café] [vraiment ?!]"
      "P([le café] [vraiment ?!])";
    says "a percent kept as code" "\n```\n% kept\n```" "C(% kept)";
    says "titles" "\n= A =\n== B ==[lab-1]\n+ C +\n++ D ++\n+ E +"
      "H1(A) H2(B) H1(1. C) H2(1.1. D) H1(2. E)";
    says "not titles" "\n= a\n== b =" "P(= a == b =)";
    says "marks" "\n**b** //i// __u__ --s-- ``m``" "P(*b* /i/ _u_ ~s~ `m`)";
    says "marks glued to their words" "\n** a ** ****b**** c**d e**f"
      "P(** a ** ***b*** c*d e*f)";
    says "no marks within" "\n\"\"**a**\"\" ``//b//``" "P(**a** `//b//`)";
    says "addresses" "\nhttp://a.org//b//c, www.d.org or e@f.org."
      "P(<http://a.org//b//c http://a.org//b//c>, <www.d.org http://www.d.org> \
       or <e@f.org mailto:e@f.org>.)";
    says "links" "\n[a **b** other.t2t] [c d]"
      "P(<a  other.t2t><*b* other.t2t> <c d>)";
    says "pictures" "\n[a.png] [[b.png] http://c.org]" "P(!a.png !b.png)";
    says "lists" "\n- a\n  more\n  + b\n  + c\n- d\n\n\ne"
      "L(-P(a more) L(1P(b),2P(c)),-P(d)) P(e)";
    says "a blank in a list" "\n- a\n\nstill\n\n\nout"
      "L(-P(a) P(still)) P(out)";
    says "an item with no words ends it" "\n- a\n-\nb" "L(-P(a)) P(b)";
    says "a title ends it" "\n- a\n\n= b =" "L(-P(a)) H1(b)";
    says "terms" "\n: a\n  b" "P(*a*) P(b)";
    says "quotes" "\n\ta\n\t\tb\n\tc" "Q(P(a) Q(P(b)) P(c))";
    says "a mark closed after an address" "\n**a http://b.org**"
      "P(*a *<*http://b.org* http://b.org>)";
    says "no list nor title in a quote" "\n\t- a\n\t= b =" "Q(P(- a = b =))";
    says "a rule of equal signs" "\n=------------------=" "R";
    says "areas" "\n``` a\n\"\"\" **b**\n'''\n<c>\n'''" "C(a) P(**b** ) C(<c>)";
    says "a table" "\n|| A | B |\n| c |  d  |\n|    e | |" "T(rc [A|B] c|d;e|)";
    says "rules" "\n--------------------\n====================" "R R";
  ]

let t2t_looks () =
  Alcotest.(check (list (pair (pair int int) (pair bool bool))))
    "spans"
    [
      ((0, 3), (false, false));
      ((3, 5), (false, true));
      ((5, 6), (true, false));
      ((6, 8), (false, true));
      ((8, 9), (false, false));
      ((9, 12), (false, true));
    ]
    (List.map
       (fun (s : Source.span) ->
         ((s.from, s.upto), (s.look.bold, s.look.muted)))
       (t2t.spans "\na **b**\n% c"))

(* Whatever is written is read, its spans from its first byte to its last. *)
let t2t_covers =
  QCheck2.Test.make ~count:5000 ~name:"txt2tags reads anything"
    QCheck2.Gen.(
      map (String.concat "")
        (list_size (int_range 0 30)
           (oneof_list
              [
                "**";
                "//";
                "__";
                "--";
                "``";
                "\"\"";
                "''";
                "```";
                "%";
                "%%%";
                "=";
                "+";
                "-";
                ":";
                "|";
                "||";
                "[";
                "]";
                " ";
                "  ";
                "\t";
                "\n";
                "a";
                ".";
                "@";
                "http://";
                "www.";
                ".png";
                "é";
              ])))
    (fun text ->
      ignore (t2t.page text : Page.block list);
      let upto =
        List.fold_left
          (fun at (s : Source.span) ->
            if s.from = at && s.upto > at then s.upto else -1)
          0 (t2t.spans text)
      in
      upto = String.length text)

(* Syntaxes described in files *)

module Syntaxes = Document.Syntaxes

let described name =
  match Document.Described.of_string (List.assoc name Syntaxes.examples) with
  | Ok syntax -> syntax
  | Error why -> Alcotest.failf "%s: %s" name why

let org = described "org.syntax"
let dokuwiki = described "dokuwiki.syntax"
let typst = described "typst.syntax"
let asciidoc = described "asciidoc.syntax"
let mediawiki = described "mediawiki.syntax"
let gemtext = described "gemtext.syntax"
let rst = described "rst.syntax"

let reads (syntax : Document.Syntax.t) name text expected =
  Alcotest.test_case
    (syntax.name ^ ": " ^ name)
    `Quick
    (fun () ->
      Alcotest.(check string)
        name expected
        (String.concat " " (List.map shape (syntax.page text))))

let described_pages =
  [
    reads org "titles" "#+TITLE: T\n* A\n** B\n# hidden\n#+options: x\ntext"
      "H1(T) H1(A) H2(B) P(text)";
    reads org "marks" "*b* /i/ _u_ +s+ ~c~ =v= snake_case_name a/b/c"
      "P(*b* /i/ _u_ ~s~ `c` `v` snake_case_name a/b/c)";
    reads org "links"
      "[[http://a.org][an *a*]] [[b.org]] [[p.png]] http://c.org"
      "P(<an  http://a.org><*a* http://a.org> <b.org b.org> !p.png \
       <http://c.org http://c.org>)";
    reads org "lists" "- a\n  - b\n- [X] c\n\n1. d\n2. e\ntext"
      "L(-P(a) L(-P(b)),?P(c)) L(1P(d),2P(e)) P(text)";
    reads org "blocks"
      "#+begin_src c\n\
       # x\n\
       #+end_src\n\
       #+BEGIN_QUOTE\n\
       q\n\
       #+END_QUOTE\n\
       #+BEGIN_COMMENT\n\
       no\n\
       #+END_COMMENT\n\
       -----"
      "C(# x) Q(P(q)) R";
    reads typst "a comment on a line" "/* a */\nb\n/* c */ d\ne" "P(b d e)";
    reads typst "a comment's end after words" "/* a\nb */\nc" "P(c)";
    reads typst "a quote on a line" "#quote(block: true)[q [x]]\nb"
      "Q(P(q [x])) P(b)";
    reads typst "a quote from its opening" "#quote(block: true)[a [x]\nb]\nc"
      "Q(P(a [x] b)) P(c)";
    reads dokuwiki "code on a line" "<code bash>x</code>\nb" "C(x) P(b)";
    reads dokuwiki "code ended after words" "<code>\nx\ny</code>\nb"
      "C(x\ny) P(b)";
    reads dokuwiki "a block never closed is words" "<code>\nb" "P(<code> b)";
    reads org "a table" "| a | [[u][l]] |\n|---+---|\n| c | d |"
      "T(ll [a|<l u>] c|d)";
    reads dokuwiki "titles" "====== A ======\n== B ==" "H1(A) H5(B)";
    reads dokuwiki "marks"
      "**b** //i// __u__ <del>s</del> ''**c**'' http://a.org//b /* no */"
      "P(*b* /i/ _u_ ~s~ `**c**` <http://a.org//b http://a.org//b> )";
    reads dokuwiki "links" "[[a:b|the **b**]] {{p.png?200|A}}"
      "P(<the  a:b><*b* a:b> !p.png)";
    reads dokuwiki "lists" "  * a\n    - b\n  * c" "L(-P(a) L(1P(b)),-P(c))";
    reads dokuwiki "a table" "^ a ^ b ^\n| c | d |" "T(ll [a|b] c|d)";
    reads dokuwiki "quote and code" "> q\n<code bash>\n**x**\n</code>"
      "Q(P(q)) C(**x**)";
    reads typst "a page"
      "= A\n#set text()\n// no\n*b* _i_ `c` #strike[s] // no\n\n+ one\n+ two"
      "H1(A) P(*b* /i/ `c` ~s~ ) L(1P(one),2P(two))";
    reads typst "links"
      "#link(\"http://a.org\")[a] http://b.org // c\n#image(\"p.png\")"
      "P(<a http://a.org> <http://b.org http://b.org>  !p.png)";
    reads asciidoc "a page"
      ":toc:\n= A\n== B\n// no\n*b* _i_ `c`\n\n* one\n* two\n\n. three"
      "H1(A) H2(B) P(*b* /i/ `c`) L(-P(one),-P(two)) L(1P(three))";
    reads asciidoc "blocks"
      "----\n*x*\n----\n////\nno\n////\n____\nq\n____\n'''" "C(*x*) Q(P(q)) R";
    reads asciidoc "links"
      "http://a.org[the a], link:b.adoc[b] and https://c.org or [x]"
      "P(<the a http://a.org>, <b b.adoc> and <https://c.org https://c.org> or \
       [x])";
    reads mediawiki "a page"
      "== A ==\n\
       ===B===\n\
       '''b''' ''i'' <code>c</code> l'été\n\
       *one\n\
       * two\n\
       # three\n\
       ----"
      "H2(A) H3(B) P(*b* /i/ `c` l'été) L(-P(one),-P(two)) L(1P(three)) R";
    reads mediawiki "a comment on a line" "<!-- a -->\nb <!-- c -->\nd"
      "P(b  d)";
    reads mediawiki "links"
      "[[A page|the page]] [http://a.org a] [[File:p.png]]"
      "P(<the page A page> <a http://a.org> !p.png)";
    reads asciidoc "empty brackets"
      "image::a.png[]\nhttp://a.org[] link:b.adoc[]"
      "P(!a.png <http://a.org http://a.org> <b.adoc b.adoc>)";
    reads asciidoc "a table as written" "|===\n|a |b\n\n|c |d\n|==="
      "C(|a |b\n\n|c |d)";
    reads mediawiki "bold italic" "'''''x''''' y" "P(/*x*/ y)";
    reads mediawiki "a table as written" "{| class=w\n|a||b\n|}" "C(|a||b)";
    reads gemtext "lines apart"
      "# A\none\ntwo\n=> gemini://a.org the a\n=> b.gmi\nx => y\n* i\n> q"
      "H1(A) P(one) P(two) P(<the a gemini://a.org>) P(<b.gmi b.gmi>) P(x => \
       y) L(-P(i)) Q(P(q))";
    reads rst "levels as they are met" "A\n--\n\nB\n==\n\nC\n--\ntext"
      "H1(A) H2(B) H1(C) P(text)";
    reads rst "overlined" "=====\n  A\n=====\n\nB\n==\n\n====\nC\n====\n"
      "H1(A) H2(B) H1(C)";
    reads rst "an accented title" "Présentation\n============"
      "H1(Présentation)";
    reads rst "too short an underline" "abcdef\n==" "P(abcdef ==)";
    reads rst "a numbered title" "1. A\n====" "H1(1. A)";
    reads rst "a title after a list" "- a\n\nB\n---" "L(-P(a)) H1(B)";
    reads rst "a transition" "a\n\n----\n\nb" "P(a) R P(b)";
    reads rst "a comment and a picture"
      ".. no\n.. image:: p.png\n\n.. _name: http://a.org\nb" "P(!p.png) P(b)";
    reads rst "an admonition" ".. note:: Read *this*" "Q(P(Read /this/))";
    reads rst "links"
      "`a` and `b <http://b.org>`_, `c <d.rst>`__ then `e <f.rst>`_"
      "P(`a` and <b http://b.org>, <c d.rst> then <e f.rst>)";
    reads rst "code after two colons" "As::\n\n  *x*\n\n    y\n\nb"
      "P(As:) C(*x*\n\n  y) P(b)";
    reads rst "two colons alone" "a\n\n::\n\n  x" "P(a) C(x)";
    reads rst "a code directive"
      ".. code-block:: python\n   :linenos:\n\n   x = 1\nb" "C(x = 1) P(b)";
    reads rst "an admonition with a body" ".. note::\n\n   Read *this*\n\nb"
      "Q(P(Read /this/)) P(b)";
    reads rst "a comment of several lines" ".. a\n   b\n\n   c\nd" "P(d)";
    reads rst "a comment alone on its line" "..\n   b\n\nc" "P(c)";
    reads rst "a picture's options"
      ".. image:: p.png\n   :alt: x\n   :width: 200\n\nb" "P(!p.png) P(b)";
    reads rst "another directive's body" ".. topic:: A\n\n   kept" "P(kept)";
    reads rst "two colons with no code" "a::\nb" "P(a:: b)";
  ]

let html =
  match
    Document.Described.of_string
      "name = H\n\
       extensions = .h\n\
       heading1 = <h1>$text</h1>\n\
       heading2 = <h2>$text</h2>"
  with
  | Ok syntax -> syntax
  | Error why -> Alcotest.fail why

let described_tools =
  let mark syntax = Format.mark ~syntax and make syntax = Format.make ~syntax in
  [
    turns "org bold" (mark org Bold) "a $word$ here" "a *$word$* here";
    turns "and back" (mark org Bold) "a *wo$rd* here" "a wo$rd here";
    turns "org title" (make org (Heading 2)) "na$me" "** na$me";
    turns "org numbers" (make org Numbers) "$one\ntwo$" "1. $one\n2. two$";
    turns "org link" (Format.link ~syntax:org) "see $here$"
      "see [[$https://$][here]]";
    turns "dokuwiki title"
      (make dokuwiki (Heading 1))
      "na$me" "====== na$me ======";
    turns "a closing of several signs" (make html (Heading 2)) "<h1>na$me</h1>"
      "<h2>na$me</h2>";
    turns "its level changed"
      (make dokuwiki (Heading 2))
      "====== na$me ======" "===== na$me =====";
    turns "dokuwiki bullets" (make dokuwiki Bullets) "on$e" "  * on$e";
    turns "and none" (make dokuwiki Bullets) "  * on$e" "on$e";
    turns "to numbers" (make dokuwiki Numbers) "  * on$e" "  - on$e";
    turns "dokuwiki code" (mark dokuwiki Code) "$x$" "''$x$''";
    turns "typst strike" (mark typst Struck) "$x$" "#strike[$x$]";
    turns "and back again" (mark typst Struck) "#strike[$x$]" "$x$";
    turns "asciidoc bold" (mark asciidoc Bold) "$x$" "*$x$*";
    turns "asciidoc title" (make asciidoc (Heading 2)) "na$me" "== na$me";
    turns "asciidoc link"
      (Format.link ~syntax:asciidoc)
      "see $here$" "see link:$https://$[here]";
    turns "no table in asciidoc" (Format.table ~syntax:asciidoc) "a$" "a$";
    turns "mediawiki bold" (mark mediawiki Bold) "$x$" "'''$x$'''";
    turns "mediawiki title" (make mediawiki (Heading 2)) "na$me" "== na$me ==";
    turns "mediawiki link"
      (Format.link ~syntax:mediawiki)
      "see $here$" "see [$https://$ here]";
    turns "gemtext title" (make gemtext (Heading 1)) "na$me" "# na$me";
    turns "gemtext link"
      (Format.link ~syntax:gemtext)
      "$here$" "=> $https://$ here";
    turns "rst bold" (mark rst Bold) "$x$" "**$x$**";
    turns "rst link" (Format.link ~syntax:rst) "$here$" "`here <$https://$>`__";
    turns "no title in rst" (make rst (Heading 1)) "na$me" "na$me";
    turns "no table in typst" (Format.table ~syntax:typst) "a$" "a$";
  ]

let described_entered =
  let enter syntax (t : Format.t) =
    let text =
      String.sub t.text 0 t.from ^ "\n"
      ^ String.sub t.text t.from (String.length t.text - t.from)
    in
    Format.entered ~syntax ~before:t
      { text; from = t.from + 1; upto = t.from + 1 }
  in
  [
    turns "org numbered" (enter org) "1. a$" "1. a\n2. $";
    turns "org task" (enter org) "- [X] a$" "- [X] a\n- [ ] $";
    turns "out of a list" (enter dokuwiki) "  * a\n  * $" "  * a\n$";
    turns "after a title" (enter dokuwiki) "== a$ ==" "== a ==\n$";
  ]

let described_ticks () =
  let text = "- [ ] a" in
  let ticked = org.task_at text 3 in
  Alcotest.(check (result string unit)) "ticked" (Ok "- [X] a") ticked;
  Alcotest.(check (result string unit))
    "and back" (Ok text)
    (Result.bind ticked (fun t -> org.task_at t 3))

let refused () =
  let why text =
    match Document.Described.of_string text with
    | Ok _ -> "read"
    | Error why -> why
  in
  Alcotest.(check string) "no name" "it has no name" (why "extensions = .a");
  Alcotest.(check string)
    "an unknown thing" "line 2: there is no \"blod\" to say"
    (why "name = A\nblod = *$text*");
  Alcotest.(check string)
    "a mark not closed" "line 1: a mark closes, as *$text*"
    (why "bold = *$text")

(* Whatever is written is read, its spans from its first byte to its last. *)
let described_covers =
  QCheck2.Test.make ~count:3000 ~name:"a described syntax reads anything"
    QCheck2.Gen.(
      map (String.concat "")
        (list_size (int_range 0 30)
           (oneof_list
              [
                "*";
                "**";
                "/";
                "_";
                "~";
                "''";
                "#+";
                "# ";
                "- ";
                "  * ";
                "1. ";
                "[ ]";
                "[[";
                "]]";
                "][";
                "{{";
                "}}";
                "|";
                "^";
                "=";
                " ";
                "  ";
                "\n";
                "a";
                ".";
                "http://";
                "<code";
                "</code>";
                "/*";
                "*/";
                "//";
                ": ";
                "> ";
                "#+BEGIN_QUOTE\n";
                "#+END_QUOTE";
                "é";
                ".png";
                "#strike[";
                "]";
                "-";
                "::";
                ".. ";
                ".. code::";
                "`";
                " <";
                ">`_";
              ])))
    (fun text ->
      List.for_all
        (fun (syntax : Document.Syntax.t) ->
          ignore (syntax.page text : Page.block list);
          let upto =
            List.fold_left
              (fun at (s : Source.span) ->
                if s.from = at && s.upto > at then s.upto else -1)
              0 (syntax.spans text)
          in
          upto = String.length text)
        [ org; dokuwiki; typst; asciidoc; mediawiki; gemtext; rst ])

let () =
  Alcotest.run "document"
    [
      ("marks", marks);
      ("described tools", described_tools @ described_entered);
      ( "described",
        described_pages
        @ [
            Alcotest.test_case "a task" `Quick described_ticks;
            Alcotest.test_case "a wrong file" `Quick refused;
            QCheck_alcotest.to_alcotest described_covers;
          ] );
      ("txt2tags tools", t2t_tools @ t2t_entered);
      ("measures", [ Alcotest.test_case "asked once" `Quick remembers ]);
      ("comments", comments);
      ("plain text", plain_pages);
      ( "txt2tags",
        t2t_pages
        @ [
            Alcotest.test_case "looks" `Quick t2t_looks;
            QCheck_alcotest.to_alcotest t2t_covers;
          ] );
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
