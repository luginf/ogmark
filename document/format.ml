type t = { text : string; from : int; upto : int }

type paragraph = Syntax.paragraph =
  | Text
  | Heading of int
  | Bullets
  | Numbers
  | Tasks
  | Quote

let sub text from upto = String.sub text from (upto - from)

(* [text] with its bytes from [from] up to [upto] replaced. *)
let replace text from upto by =
  sub text 0 from ^ by ^ sub text upto (String.length text)

let is_space c = Char.equal c ' ' || Char.equal c '\t' || Char.equal c '\n'

(* A letter, a digit, or a byte of one past ASCII. *)
let is_word c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '\x80' .. '\xff' -> true
  | _ -> false

(* The selection without the spaces at its ends, or the caret's word. *)
let meant { text; from; upto } =
  let size = String.length text in
  if from = upto then
    let rec back i =
      if i > 0 && is_word text.[i - 1] then back (i - 1) else i
    in
    let rec on i = if i < size && is_word text.[i] then on (i + 1) else i in
    (back from, on upto)
  else
    let rec on i = if i < upto && is_space text.[i] then on (i + 1) else i in
    let from' = on from in
    let rec back i =
      if i > from' && is_space text.[i - 1] then back (i - 1) else i
    in
    (from', back upto)

let line_start text at =
  match String.rindex_from_opt text (at - 1) '\n' with
  | Some i -> i + 1
  | None -> 0
  | exception Invalid_argument _ -> 0

let line_end text at =
  match String.index_from_opt text at '\n' with
  | Some i -> i
  | None -> String.length text

(* What the line that starts at [at] is. *)
let start (syntax : Syntax.t) text at = syntax.line text at (line_end text at)

let is_marked ~(syntax : Syntax.t) mark { text; from; upto } =
  Option.is_some (syntax.marked text mark ~from ~upto)

(* The lines of the selection, as where each starts: with the last only as
   far as it is selected. *)
let selected_lines text ~from ~upto =
  let rec next at found =
    let ends = line_end text at in
    if ends + 1 < upto then next (ends + 1) (at :: found)
    else List.rev (at :: found)
  in
  next (line_start text from) []

let wrap syntax (before, after) { text; from; upto } =
  let n = String.length before and m = String.length after in
  (* Each line on its own, as no mark goes past its paragraph. *)
  let pieces =
    List.filter_map
      (fun at ->
        let line = start syntax text at in
        let first = Int.max from line.content in
        let last = Int.min upto line.close in
        let first, last =
          if first < last then meant { text; from = first; upto = last }
          else (first, first)
        in
        if first < last then Some (first, last) else None)
      (selected_lines text ~from ~upto)
  in
  match pieces with
  | [] ->
      {
        text = replace text from upto (before ^ after);
        from = from + n;
        upto = from + n;
      }
  | (first, _) :: _ ->
      let text, last =
        List.fold_left
          (fun (text, _) (first, last) ->
            ( replace text first last (before ^ sub text first last ^ after),
              last ))
          (text, upto) (List.rev pieces)
      in
      let last = match List.rev pieces with (_, l) :: _ -> l | [] -> last in
      {
        text;
        from = first + n;
        upto = last + ((n + m) * (List.length pieces - 1)) + n;
      }

let mark ~(syntax : Syntax.t) mark t =
  match
    (syntax.marked t.text mark ~from:t.from ~upto:t.upto, syntax.delimiter mark)
  with
  | Some ({ from; upto; look = _ }, n, m), _ ->
      let inside = sub t.text (from + n) (upto - m) in
      let moved at = Int.max from (Int.min (upto - n - m) (at - n)) in
      {
        text = replace t.text from upto inside;
        from = moved t.from;
        upto = moved t.upto;
      }
  | None, Some ((before, _) as delimiter) ->
      let caret = t.from = t.upto in
      let from, upto = meant t in
      let wrapped = wrap syntax delimiter { t with from; upto } in
      (* A word marked without selecting it leaves its caret where it was. *)
      if caret && from < upto then
        let at = t.from + String.length before in
        { wrapped with from = at; upto = at }
      else wrapped
  | None, None -> t

let paragraph ~syntax { text; from; _ } =
  (start syntax text (line_start text from)).kind

let same_kind a b =
  match (a, b) with
  | Text, Text
  | Bullets, Bullets
  | Numbers, Numbers
  | Tasks, Tasks
  | Quote, Quote ->
      true
  | Heading n, Heading m -> n = m
  | (Text | Heading _ | Bullets | Numbers | Tasks | Quote), _ -> false

(* A change of the bytes from [first] up to [last]; [after] where it is of a
   line's closing mark, which a caret at its start stays before. *)
type edit = { first : int; last : int; by : string; after : bool }

let make ~(syntax : Syntax.t) kind ({ text; from; upto } as t) =
  let kind = if same_kind kind (paragraph ~syntax t) then Text else kind in
  let starts = selected_lines text ~from ~upto in
  let several = match starts with _ :: _ :: _ -> true | [] | [ _ ] -> false in
  (* Blank lines between the selection's are left so. *)
  let lines =
    List.filter
      (fun at ->
        (not several)
        || not (String.equal (String.trim (sub text at (line_end text at))) ""))
      starts
  in
  let edits =
    List.concat
      (List.mapi
         (fun place at ->
           let s = start syntax text at in
           let before, closing = syntax.prefix kind place in
           let ends = line_end text at in
           (* From one title to another, only the closing mark is replaced:
              a label may follow it. *)
           let closed =
             match (s.kind, kind) with
             | Heading _, Heading _ when s.close < ends -> s.closed
             | _ -> ends
           in
           [
             {
               first = at + s.indent;
               last = s.content;
               by = before;
               after = false;
             };
             { first = s.close; last = closed; by = closing; after = true };
           ])
         lines)
  in
  (* Where a byte of the text is after the edits: one in a mark replaced is
     past the mark that takes its place. *)
  let moved byte =
    List.fold_left
      (fun shift { first; last; by; after } ->
        if after && byte <= first then shift
        else if byte >= last then shift + String.length by - (last - first)
        else if byte >= first then shift + (first + String.length by - byte)
        else shift)
      0 edits
    + byte
  in
  let changed =
    List.fold_left
      (fun text { first; last; by; after = _ } -> replace text first last by)
      text (List.rev edits)
  in
  { text = changed; from = moved from; upto = moved upto }

let link ~(syntax : Syntax.t) ({ text; from; upto } as t) =
  match syntax.link with
  | None -> t
  | Some write ->
      let shown = if from = upto then "text" else sub text from upto in
      let address = "https://" in
      let link, words, target = write ~shown ~address in
      let made = replace text from upto link in
      if from = upto then
        let at = from + words in
        { text = made; from = at; upto = at + String.length shown }
      else
        let at = from + target in
        { text = made; from = at; upto = at + String.length address }

let image ~(syntax : Syntax.t) ~file ({ text; from; upto } as t) =
  match syntax.image with
  | None -> t
  | Some write ->
      let made = write ~description:(sub text from upto) ~file in
      let at = from + String.length made in
      { text = replace text from upto made; from = at; upto = at }

let table ~(syntax : Syntax.t) ({ text; from; upto = _ } as t) =
  match syntax.table with
  | None -> t
  | Some (made, heading) ->
      let first = "Heading" in
      let starts = line_start text from and ends = line_end text from in
      let blank = String.equal (String.trim (sub text starts ends)) "" in
      let at = if blank then starts else ends in
      (* A table needs a blank line before it, and one after. *)
      let before =
        if not blank then "\n\n"
        else if starts > 1 && not (Char.equal text.[starts - 2] '\n') then "\n"
        else ""
      in
      let after = if ends < String.length text then "" else "\n" in
      let into = at + String.length before + heading in
      {
        text =
          replace text at (if blank then ends else at) (before ^ made ^ after);
        from = into;
        upto = into + String.length first;
      }

let entered ~(syntax : Syntax.t) ~before t =
  let size = String.length before.text in
  let typed_enter =
    before.from = before.upto && t.from = t.upto
    && t.from = before.from + 1
    && String.length t.text = size + 1
    && Char.equal t.text.[before.from] '\n'
    && String.equal (sub t.text 0 before.from) (sub before.text 0 before.from)
  in
  if not typed_enter then t
  else
    let at = line_start before.text before.from in
    let s = start syntax before.text at in
    let ends = line_end before.text at in
    if before.from < s.content then t
    else if s.close < ends then
      (* A closing mark follows: the new line goes after it. *)
      {
        text = replace before.text ends ends "\n";
        from = ends + 1;
        upto = ends + 1;
      }
    else if
      String.equal (String.trim (sub before.text s.content before.from)) ""
      && before.from = line_end before.text at
    then
      match s.kind with
      | Bullets | Numbers | Tasks ->
          let left = syntax.list_end in
          let into = at + String.length left in
          { text = replace t.text at t.from left; from = into; upto = into }
      | Quote -> { text = replace t.text at t.from ""; from = at; upto = at }
      | Text | Heading _ -> t
    else
      let indent = sub before.text at (at + s.indent) in
      let marker = sub before.text (at + s.indent) s.content in
      Option.fold (syntax.next_marker s.kind marker) ~none:t ~some:(fun next ->
          let into = indent ^ next in
          let at = t.from + String.length into in
          { text = replace t.text t.from t.from into; from = at; upto = at })
