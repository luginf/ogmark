(* txt2tags, read line by line, as txt2tags does: what is on the page and how
   the text is shown while edited come of the same reading. A line is the bytes
   of the text from one to another, so that what is quoted or in a list's item
   is read as the rest is, further on. *)

type line = Scan.line = { from : int; upto : int }

type item =
  | Line of line
  | Verbatim of line list  (** As code, or as it is written for a target. *)
  | Raw of line list  (** Words with no marks. *)

type reading = Scan.reading = {
  text : string;
  looks : Source.look array;
  mutable marks : (Source.mark * int * int) list;
  mutable numbers : int list;  (** Of the numbered titles, by level from 1. *)
}

let is_blank = Scan.is_blank
let is_space = Scan.is_space
let sub = Scan.sub
let paint = Scan.paint
let mute = Scan.mute
let past = Scan.past
let trimmed = Scan.trimmed
let has = Scan.has
let is_blank_line = Scan.is_blank_line
let is_image = Scan.is_image
let bare_address = Scan.bare_address
let lines_of = Scan.lines_of

(* --- Titles, bars and the marks a line starts with --- *)

type title = { level : int; numbered : bool; words : line }

let title text from upto =
  let start = past text (Char.equal ' ') from upto in
  let ends = trimmed text start upto in
  (* A label after the closing signs, as [lab-1]. *)
  let ends_signs =
    if ends > start && Char.equal text.[ends - 1] ']' then
      let rec back i =
        if i <= start then ends
        else
          match text.[i - 1] with
          | '[' -> i - 1
          | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '\x80' .. '\xff'
            ->
              back (i - 1)
          | _ -> ends
      in
      back (ends - 1)
    else ends
  in
  if start >= ends_signs then None
  else
    let sign = text.[start] in
    if not (Char.equal sign '=' || Char.equal sign '+') then None
    else
      let opened = past text (Char.equal sign) start ends_signs in
      let level = opened - start in
      let closed = ends_signs - level in
      if
        level > 5 || closed <= opened
        || (not (has text closed ends_signs (String.make level sign)))
        || Char.equal text.[opened] sign
        || Char.equal text.[closed - 1] sign
      then None
      else
        Some
          {
            level;
            numbered = Char.equal sign '+';
            words = { from = opened; upto = closed };
          }

(* Twenty or more of the signs of a rule. *)
let is_bar text from upto =
  let start = past text is_blank from upto in
  let ends = trimmed text start upto in
  ends - start >= 20
  && past text (fun c -> String.contains "-_=" c) start ends = ends

type marker = {
  indent : int;
  sign : char;  (** [-], [+] or [:]. *)
  words : int;  (** Where the item's words start. *)
}

(* The start of an item of a list, or, with no words, the end of one. *)
let marker text from upto =
  let at = past text (Char.equal ' ') from upto in
  if at >= upto || not (String.contains "-+:" text.[at]) then `None
  else
    let found = { indent = at - from; sign = text.[at]; words = at + 2 } in
    if past text is_blank (at + 1) upto = upto then `End found
    else if
      Char.equal text.[at + 1] ' '
      && (Char.equal text.[at] ':' || not (Char.equal text.[at + 2] ' '))
    then `Item found
    else `None

let is_table text from upto =
  let at = past text (Char.equal ' ') from upto in
  at < upto
  && Char.equal text.[at] '|'
  &&
  let after =
    if at + 1 < upto && String.contains "|_/" text.[at + 1] then at + 2
    else at + 1
  in
  after < upto && Char.equal text.[after] ' '

let is_quote r { from; upto } = from < upto && Char.equal r.text.[from] '\t'

(* --- What is within a line --- *)

type region =
  | Verb of { inside : line; mono : bool }  (** [``x``], [""x""] or [''x'']. *)
  | Link of { words : line; address : string }
  | Image of string  (** Its file. *)
  | Linked_image of { file : line; address : string }

(* Where a pair of [sign] closes what one opened at [at], its content glued to
   both: the last pair of a run of them. *)
let closing text at upto sign =
  let pair j = Char.equal text.[j] sign && Char.equal text.[j + 1] sign in
  if at + 4 >= upto || (not (pair at)) || is_space text.[at + 2] then None
  else
    let rec find j =
      if j + 1 >= upto then None
      else if pair j && not (is_space text.[j - 1]) then
        let rec last j =
          if j + 2 < upto && Char.equal text.[j + 2] sign then last (j + 1)
          else j
        in
        Some (last j)
      else find (j + 1)
    in
    find (at + 3)

(* A local file, or a place in one, as a link names it: [a/b.t2t#c]. *)
let is_local name =
  let file, anchor =
    match String.index_opt name '#' with
    | Some i ->
        ( String.sub name 0 i,
          Some (String.sub name (i + 1) (String.length name - i - 1)) )
    | None -> (name, None)
  in
  String.for_all
    (function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
      | c -> String.contains "%._/~:,=$@&+-" c)
    file
  && Option.fold anchor ~none:true
       ~some:
         (String.for_all (function
           | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
           | c -> String.contains "_%.-" c))

(* An address of the web or of mail, written whole. *)
let is_address name =
  match bare_address name 0 0 (String.length name) with
  | Some (ends, _) -> ends = String.length name
  | None -> false

let target_of name =
  let lower = String.lowercase_ascii name in
  if String.starts_with ~prefix:"www." lower then "http://" ^ name
  else if
    String.contains name '@'
    && (not (String.contains name '/'))
    && not (String.contains name ':')
  then "mailto:" ^ name
  else name

(* [[label address]], [[image.png]] or [[[image.png] address]] at [at]. *)
let bracket r at upto =
  let text = r.text in
  let close_from i =
    let rec find i =
      if i >= upto then None
      else if Char.equal text.[i] ']' then Some i
      else if Char.equal text.[i] '[' then None
      else find (i + 1)
    in
    find i
  in
  let linked label close =
    (* The address is what follows the last space. *)
    let rec space i =
      if i <= label.from then None
      else if Char.equal text.[i - 1] ' ' then Some (i - 1)
      else space (i - 1)
    in
    match space close with
    | None -> None
    | Some space ->
        let name = sub r (space + 1) close in
        let words = { label with upto = trimmed text label.from space } in
        if
          words.upto <= words.from || String.equal name ""
          || not (is_local name || is_address name)
        then None
        else Some (words, target_of name)
  in
  if at + 1 < upto && Char.equal text.[at + 1] '[' then
    match close_from (at + 2) with
    | Some image when is_image (sub r (at + 2) image) -> (
        match close_from (image + 1) with
        | Some close -> (
            match linked { from = at + 1; upto = close } close with
            | Some (words, address) when words.upto = image + 1 ->
                Some
                  ( close + 1,
                    Linked_image
                      { file = { from = at + 2; upto = image }; address } )
            | Some _ | None -> None)
        | None -> None)
    | Some _ | None -> None
  else
    match close_from (at + 1) with
    | None -> None
    | Some close ->
        let inside = sub r (at + 1) close in
        if is_image inside then Some (close + 1, Image inside)
        else
          Option.map
            (fun (words, address) -> (close + 1, Link { words; address }))
            (linked { from = at + 1; upto = close } close)

(* The parts of a line that no mark is read in, each with where it ends, and
   the line, from its start, with them blanked out: what marks are looked for
   in. *)
let protected r { from; upto } =
  let size = upto - from in
  let mask = Bytes.of_string (sub r from upto) in
  let regions = Hashtbl.create 4 in
  let keep at ends region =
    Hashtbl.replace regions at (ends, region);
    Bytes.fill mask (at - from) (ends - at) 'x'
  in
  let rec verbs at =
    if at < upto then
      let c = r.text.[at] in
      match
        if String.contains "`\"'" c then closing r.text at upto c else None
      with
      | Some close ->
          keep at (close + 2)
            (Verb
               {
                 inside = { from = at + 2; upto = close };
                 mono = Char.equal c '`';
               });
          verbs (close + 2)
      | None -> verbs (at + 1)
  in
  verbs from;
  let after_verbs = Bytes.to_string mask in
  (* [i] is a place in the line, [from + i] in the text. *)
  let rec links i =
    if i < size then
      match
        if Char.equal after_verbs.[i] '[' then bracket r (from + i) upto
        else None
      with
      | Some (ends, region) ->
          keep (from + i) ends region;
          links (ends - from)
      | None -> (
          match bare_address after_verbs 0 i size with
          | Some (ends, address) ->
              keep (from + i) (from + ends)
                (Link
                   { words = { from = from + i; upto = from + ends }; address });
              links ends
          | None -> links (i + 1))
  in
  links 0;
  (regions, Bytes.to_string mask)

let is_on (style : Page.style) = function
  | `Bold -> style.bold
  | `Italic -> style.italic
  | `Under -> style.underline
  | `Struck -> style.struck

let inline r ({ from; upto } as line) : Page.inline list =
  let regions, mask = protected r line in
  let found = ref [] and words = Buffer.create 64 in
  let flush style =
    if Buffer.length words > 0 then (
      found := Page.Words (style, Buffer.contents words) :: !found;
      Buffer.clear words)
  in
  let put one = found := one :: !found in
  let mark_of = function
    | '*' -> Some (`Bold, Some Source.Bold)
    | '/' -> Some (`Italic, Some Source.Italic)
    | '_' -> Some (`Under, None)
    | '-' -> Some (`Struck, Some Source.Struck)
    | _ -> None
  in
  (* [mask] is what marks are looked for in, from the byte [base] on. *)
  let rec run ((mask, base) as seen) (style : Page.style) at upto =
    if at >= upto then flush style
    else
      match Hashtbl.find_opt regions at with
      | Some (ends, region) ->
          flush style;
          shown style at ends region;
          run seen style ends upto
      | None -> (
          let sign = mask.[at - base] in
          (* One already on is words, as in [****b****]. *)
          let opened =
            match mark_of sign with
            | Some ((kind, _) as mark) when not (is_on style kind) ->
                Option.map
                  (fun close -> (mark, base + close))
                  (closing mask (at - base) (upto - base) sign)
            | Some _ | None -> None
          in
          match opened with
          | Some ((kind, mark), close) ->
              flush style;
              mute r at (at + 2);
              mute r close (close + 2);
              Option.iter
                (fun mark -> r.marks <- (mark, at, close + 2) :: r.marks)
                mark;
              let inner =
                match kind with
                | `Bold ->
                    paint r (at + 2) close (fun l -> { l with bold = true });
                    { style with bold = true }
                | `Italic ->
                    paint r (at + 2) close (fun l -> { l with italic = true });
                    { style with italic = true }
                | `Under -> { style with underline = true }
                | `Struck -> { style with struck = true }
              in
              run seen inner (at + 2) close;
              run seen style (close + 2) upto
          | None ->
              Buffer.add_char words r.text.[at];
              run seen style (at + 1) upto)
  and shown style at ends = function
    | Verb { inside; mono } ->
        mute r at inside.from;
        mute r inside.upto ends;
        if mono then (
          r.marks <- (Source.Code, at, ends) :: r.marks;
          paint r inside.from inside.upto (fun l -> { l with fixed = true }));
        put
          (Page.Words ({ style with code = mono }, sub r inside.from inside.upto))
    | Link { words = label; address } ->
        (* A bare address is all its words; a named one is in brackets. *)
        if label.from > at then mute r at ends;
        paint r label.from label.upto (fun l ->
            { l with muted = false; link = true });
        let linked = { style with link = Some address } in
        if label.from = at then
          put (Page.Words (linked, sub r label.from label.upto))
        else (
          (* A link's words may be marked. *)
          run
            (sub r label.from label.upto, label.from)
            linked label.from label.upto;
          flush linked)
    | Image file ->
        mute r at ends;
        put (Page.Picture { file; description = "" })
    | Linked_image { file; address = _ } ->
        mute r at ends;
        put
          (Page.Picture { file = sub r file.from file.upto; description = "" })
  in
  run (mask, from) Page.plain from upto;
  List.rev !found

(* The words of several lines, a space between them. *)
let flowed r lines =
  let rec join = function
    | [] -> []
    | [ line ] -> inline r line
    | line :: rest ->
        let words = inline r line in
        words @ (Page.Words (Page.plain, " ") :: join rest)
  in
  join
    (List.map
       (fun { from; upto } ->
         let from = past r.text is_blank from upto in
         { from; upto = trimmed r.text from upto })
       lines)

(* --- Tables --- *)

(* A row's cells, each with its alignment, and whether it heads the table. *)
let row r { from; upto } =
  let text = r.text in
  let start = past text (Char.equal ' ') from upto in
  let bars = past text (Char.equal '|') start upto in
  let heads = bars - start >= 2 in
  let after =
    if bars < upto && String.contains "_/" text.[bars] then bars + 1 else bars
  in
  paint r start upto (fun look -> { look with fixed = true });
  mute r start after;
  (* A cell ends at a space, bars, and a space or the line's end. *)
  let rec separator at =
    if at >= upto then None
    else if Char.equal text.[at] ' ' then
      let ends = past text (Char.equal '|') (at + 1) upto in
      if ends > at + 1 && (ends = upto || Char.equal text.[ends] ' ') then
        Some (at, ends)
      else separator (at + 1)
    else separator (at + 1)
  in
  let cell from upto =
    let first = past text is_blank from upto in
    let last = trimmed text first upto in
    let align : Page.align =
      (* Past the one space that parts it from the bar. *)
      if first - from < 2 then Left
      else if upto - last >= 1 then Center
      else Right
    in
    (align, inline r { from = first; upto = last })
  in
  let rec cells at found =
    match separator at with
    | Some (stop, ends) ->
        mute r (stop + 1) ends;
        let found = cell at stop :: found in
        if past text is_blank ends upto = upto then List.rev found
        else cells ends found
    | None -> List.rev (cell at upto :: found)
  in
  (heads, cells after [])

let table r lines : Page.block =
  let rows = List.map (row r) lines in
  let columns =
    List.fold_left
      (fun most (_, cells) -> Int.max most (List.length cells))
      0 rows
  in
  let padded empty cells =
    List.init columns (fun i ->
        Option.value (List.nth_opt cells i) ~default:empty)
  in
  let words cells = padded [] (List.map snd cells) in
  let aligns =
    List.init columns (fun i ->
        List.fold_left
          (fun (found : Page.align) (heads, cells) ->
            match (found, List.nth_opt cells i) with
            | Left, Some (align, _) when not heads -> align
            | _ -> found)
          Page.Left rows)
  in
  let heads, rows =
    match rows with
    | (true, cells) :: rest -> (words cells, rest)
    | _ -> ([], rows)
  in
  Table { aligns; heads; rows = List.map (fun (_, cells) -> words cells) rows }

(* --- Blocks --- *)

let heading r (found : title) from upto : Page.block =
  let { level; numbered; words } = found in
  let size : Source.size = if level = 1 then Title else Section in
  paint r from upto (fun look -> { look with size; bold = true });
  mute r from words.from;
  mute r words.upto upto;
  let number =
    if not numbered then []
    else
      let kept = List.filteri (fun i _ -> i < level - 1) r.numbers in
      let kept = kept @ List.init (level - 1 - List.length kept) (fun _ -> 0) in
      let next =
        1 + Option.value (List.nth_opt r.numbers (level - 1)) ~default:0
      in
      r.numbers <- kept @ [ next ];
      [
        Page.Words
          ( Page.plain,
            String.concat "." (List.map Int.to_string r.numbers) ^ ". " );
      ]
  in
  let first = past r.text is_blank words.from words.upto in
  Heading
    ( level,
      number @ inline r { from = first; upto = trimmed r.text first words.upto }
    )

let lines_text r lines =
  String.concat "\n" (List.map (fun { from; upto } -> sub r from upto) lines)

(* How deep in quotes and lists the reading may go. *)
let deepest = 32

let starts_block r ({ from; upto } as line) =
  is_blank_line r line || is_quote r line
  || Option.is_some (title r.text from upto)
  || is_bar r.text from upto || is_table r.text from upto
  ||
  match marker r.text from upto with
  | `Item _ -> true
  | `End _ | `None -> false

let rec blocks r depth (items : item list) : Page.block list =
  match items with
  | [] -> []
  | Verbatim lines :: rest ->
      Page.Code (lines_text r lines) :: blocks r depth rest
  | Raw lines :: rest ->
      let words =
        List.concat_map
          (fun { from; upto } ->
            [ Page.Words (Page.plain, sub r from upto ^ " ") ])
          lines
      in
      Page.Paragraph words :: blocks r depth rest
  | Line ({ from; upto } as line) :: rest -> (
      if is_blank_line r line then blocks r depth rest
      else if depth < deepest && is_quote r line then quote r depth items
      else
        match title r.text from upto with
        | Some found when not (is_bar r.text from upto) ->
            let block = heading r found from upto in
            block :: blocks r depth rest
        | Some _ | None -> (
            if is_bar r.text from upto then (
              mute r from upto;
              Page.Rule :: blocks r depth rest)
            else if is_table r.text from upto then
              let rec gather found = function
                | Line ({ from; upto } as line) :: rest
                  when is_table r.text from upto ->
                    gather (line :: found) rest
                | rest -> (List.rev found, rest)
              in
              let lines, rest = gather [] items in
              let block = table r lines in
              block :: blocks r depth rest
            else
              match marker r.text from upto with
              | `Item found when depth < deepest -> list r depth found items
              | `Item _ | `End _ | `None ->
                  let rec gather found = function
                    | Line line :: rest when not (starts_block r line) ->
                        gather (line :: found) rest
                    | rest -> (List.rev found, rest)
                  in
                  let lines, rest = gather [ line ] rest in
                  let block = Page.Paragraph (flowed r lines) in
                  block :: blocks r depth rest))

and quote r depth items =
  let rec gather found = function
    | Line line :: rest when is_quote r line ->
        mute r line.from (line.from + 1);
        gather (Line { line with from = line.from + 1 } :: found) rest
    | rest -> (List.rev found, rest)
  in
  let inside, rest = gather [] items in
  let block = Page.Quote (quoted r (depth + 1) inside) in
  block :: blocks r depth rest

(* What is quoted is words, rules and quotes: a list's or a title's marks are
   not read there. *)
and quoted r depth (items : item list) : Page.block list =
  match items with
  | [] -> []
  | (Verbatim _ | Raw _) :: _ -> blocks r depth items
  | Line ({ from; upto } as line) :: rest ->
      if is_blank_line r line then quoted r depth rest
      else if depth < deepest && is_quote r line then quote r depth items
      else if is_bar r.text from upto then (
        mute r from upto;
        Page.Rule :: quoted r depth rest)
      else
        let rec gather found = function
          | Line ({ from; upto } as line) :: rest
            when (not (is_blank_line r line))
                 && (not (is_quote r line))
                 && not (is_bar r.text from upto) ->
              gather (line :: found) rest
          | rest -> (List.rev found, rest)
        in
        let lines, rest = gather [ line ] rest in
        let block = Page.Paragraph (flowed r lines) in
        block :: quoted r depth rest

(* The items of a list of one sign at one indent, from the first of [items]. A
   list ends at two blank lines, at an item with no words, at a title, or at an
   item less indented or of another sign. *)
and list r depth (first : marker) items =
  (* What is in the item, and what follows it. *)
  let rec body found = function
    | [] -> (List.rev found, [], false)
    | ((Verbatim _ | Raw _) as block) :: rest -> body (block :: found) rest
    | Line ({ from; upto } as line) :: rest as all -> (
        if is_blank_line r line then
          match rest with
          | Line next :: after when is_blank_line r next ->
              (List.rev found, after, false)
          | _ -> body (Line line :: found) rest
        else if Option.is_some (title r.text from upto) then
          (List.rev found, all, false)
        else
          match marker r.text from upto with
          | `Item next when next.indent <= first.indent ->
              let same =
                next.indent = first.indent && Char.equal next.sign first.sign
              in
              (List.rev found, all, same)
          | `End ending when ending.indent <= first.indent ->
              (* One less indented ends a list further out too. *)
              if ending.indent = first.indent then (
                mute r from upto;
                (List.rev found, rest, false))
              else (List.rev found, all, false)
          | `Item _ | `End _ | `None -> body (Line line :: found) rest)
  in
  let rec each found = function
    | Line { from; upto } :: rest -> (
        match marker r.text from upto with
        | `Item { sign; words; indent = _ } ->
            mute r from words;
            let inside, after, again = body [] rest in
            let head = { from = words; upto } in
            let item = (head, sign, inside) in
            if again then each (item :: found) after
            else (List.rev (item :: found), after)
        | `End _ | `None -> (List.rev found, rest))
    | rest -> (List.rev found, rest)
  in
  let found, rest = each [] items in
  let within head inside =
    (* The item's first line is its words, whatever they start with. *)
    let rec gather lines = function
      | Line line :: rest when not (starts_block r line) ->
          gather (line :: lines) rest
      | rest -> (List.rev lines, rest)
    in
    let lines, rest = gather [ head ] inside in
    let words = flowed r lines in
    Page.Paragraph words :: blocks r (depth + 1) rest
  in
  let listed =
    if Char.equal first.sign ':' then
      List.concat_map
        (fun (head, _, inside) ->
          paint r head.from head.upto (fun l -> { l with bold = true });
          let term =
            List.map
              (function
                | Page.Words (style, text) ->
                    Page.Words ({ style with bold = true }, text)
                | other -> other)
              (flowed r [ head ])
          in
          Page.Paragraph term :: blocks r (depth + 1) inside)
        found
    else
      [
        Page.List
          (List.mapi
             (fun place (head, _, inside) : Page.item ->
               let mark : Page.mark =
                 if Char.equal first.sign '+' then Number (place + 1)
                 else Bullet
               in
               { mark; blocks = within head inside })
             found);
      ]
  in
  listed @ blocks r depth rest

(* --- Comments and verbatim areas --- *)

(* A line that is [fence] and blanks. *)
let is_fence r { from; upto } fence =
  has r.text from upto fence
  && past r.text is_blank (from + String.length fence) upto = upto

let macros =
  [
    "appname";
    "appurl";
    "appversion";
    "cc";
    "cmdline";
    "currentfile";
    "date";
    "encoding";
    "header1";
    "header2";
    "header3";
    "infile";
    "mtime";
    "outfile";
    "target";
  ]

(* A comment starts its line with a percent sign; one of txt2tags' macros, as
   [%%date], is words, and the table of contents' is left out. *)
let is_comment r { from; upto } =
  from < upto
  && Char.equal r.text.[from] '%'
  && not
       (has r.text from upto "%%"
       &&
       let start = from + 2 in
       let ends =
         past r.text
           (function
             | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false)
           start upto
       in
       List.mem (String.lowercase_ascii (sub r start ends)) macros)

let fences = [ ("```", `Verbatim); ("'''", `Verbatim); ("\"\"\"", `Raw) ]

(* The lines as items, comments left out and areas gathered. *)
let gathered r lines =
  let area kind lines =
    match kind with
    | `Verbatim ->
        List.iter
          (fun { from; upto } ->
            paint r from upto (fun l -> { l with fixed = true }))
          lines;
        Verbatim lines
    | `Raw -> Raw lines
  in
  let rec next found = function
    | [] -> List.rev found
    | ({ from; upto } as line) :: rest -> (
        if is_fence r line "%%%" then comment found line rest
        else if is_comment r line then (
          mute r from upto;
          next found rest)
        else
          match
            List.find_opt (fun (fence, _) -> is_fence r line fence) fences
          with
          | Some (fence, kind) ->
              mute r from upto;
              inside found fence kind [] rest
          | None -> (
              match
                List.find_opt
                  (fun (fence, _) ->
                    has r.text from upto (fence ^ " ") && upto > from + 4)
                  fences
              with
              | Some (_, kind) ->
                  mute r from (from + 3);
                  next
                    (area kind [ { line with from = from + 4 } ] :: found)
                    rest
              | None -> next (Line line :: found) rest))
  and comment found { from; upto } rest =
    mute r from upto;
    let rec skip = function
      | [] -> next found []
      | ({ from; upto } as line) :: rest ->
          mute r from upto;
          if is_fence r line "%%%" then next found rest else skip rest
    in
    skip rest
  and inside found fence kind gathered = function
    | [] -> next (area kind (List.rev gathered) :: found) []
    | ({ from; upto } as line) :: rest ->
        if is_fence r line fence then (
          mute r from upto;
          next (area kind (List.rev gathered) :: found) rest)
        else inside found fence kind (line :: gathered) rest
  in
  next [] lines

let read text =
  let r = Scan.reading text in
  let page = blocks r 0 (gathered r (lines_of text)) in
  (r, page)

(* --- What the toolbar writes --- *)

let page text = snd (read text)
let spans text = Source.runs (fst (read text)).looks

let marked text mark ~from ~upto =
  let same (a : Source.mark) (b : Source.mark) =
    match (a, b) with
    | Bold, Bold | Italic, Italic | Struck, Struck | Code, Code -> true
    | (Bold | Italic | Struck | Code), _ -> false
  in
  List.fold_left
    (fun found (kind, first, last) ->
      if not (same kind mark && first <= from && upto <= last) then found
      else
        match found with
        | Some ((span : Source.span), _, _)
          when span.upto - span.from <= last - first ->
            found
        | Some _ | None ->
            Some
              ( ({ from = first; upto = last; look = Source.plain }
                  : Source.span),
                2,
                2 ))
    None (fst (read text)).marks

let line text at ends : Syntax.line =
  let indent = past text is_blank at ends - at in
  let found ?(close = ends) ?(closed = ends) kind content : Syntax.line =
    { indent; kind; content = Int.min ends content; close; closed }
  in
  if at < ends && Char.equal text.[at] '\t' then
    { indent = 0; kind = Quote; content = at + 1; close = ends; closed = ends }
  else
    (* One just made has no words yet, between its two spaces. *)
    let empty =
      let start = at + indent in
      let last = trimmed text start ends in
      let level = past text (Char.equal '=') start last - start in
      if
        level >= 1 && level <= 5
        && last - start = (2 * level) + 2
        && has text (start + level) last ("  " ^ String.make level '=')
      then Some (level, start + level + 1)
      else None
    in
    match (empty, title text at ends) with
    | Some (level, inside), _ ->
        found ~close:inside ~closed:(inside + level + 1) (Heading level) inside
    | None, Some { level; words; numbered = _ } ->
        let first = past text is_blank words.from words.upto in
        let last = trimmed text first words.upto in
        found ~close:last ~closed:(words.upto + level) (Heading level) first
    | None, None -> (
        match marker text at ends with
        | `Item { sign = '-'; words; _ } | `End { sign = '-'; words; _ } ->
            found Bullets words
        | `Item { sign = '+'; words; _ } | `End { sign = '+'; words; _ } ->
            found Numbers words
        | `Item _ | `End _ | `None -> found Text (at + indent))

let prefix (kind : Syntax.paragraph) _place =
  match kind with
  | Text | Tasks -> ("", "")
  | Heading n -> (String.make n '=' ^ " ", " " ^ String.make n '=')
  | Bullets -> ("- ", "")
  | Numbers -> ("+ ", "")
  | Quote -> ("\t", "")

let syntax : Syntax.t =
  {
    name = "txt2tags";
    extensions = [ ".t2t" ];
    mime = "text/x-txt2tags";
    page;
    spans;
    marked;
    task_at = (fun _ _ -> Error ());
    delimiter =
      (fun mark ->
        let both d = Some (d, d) in
        match mark with
        | Bold -> both "**"
        | Italic -> both "//"
        | Struck -> both "--"
        | Code -> both "``");
    line;
    prefix;
    next_marker =
      (fun kind marker ->
        match kind with
        | Bullets | Numbers | Quote -> Some marker
        | Text | Heading _ | Tasks -> None);
    list_end = "\n\n";
    offers =
      (function
      | Tasks -> false
      | Text | Heading _ | Bullets | Numbers | Quote -> true);
    link =
      Some
        (fun ~shown ~address ->
          (Printf.sprintf "[%s %s]" shown address, 1, String.length shown + 2));
    image =
      Some
        (fun ~description ~file ->
          (* It has no description, and its file no space. *)
          let file = String.concat "%20" (String.split_on_char ' ' file) in
          description ^ "[" ^ file ^ "]");
    table = Some ("|| Heading | Heading |\n| Cell    | Cell    |\n", 3);
  }
