(* A syntax described by templates, as [bold = *$text*], and the reading of a
   text by them. *)

(* What a line or a run is written as, around its words. *)
type template = { before : string; after : string }
type part = Lit of string | Slot of string
type style = Bold | Italic | Under | Struck | Code
type kind = Heading of int | Bullet | Number | Task | Done | Quote | Comment
type block = Comment_block | Code_block | Quote_block

type description = {
  name : string;
  extensions : string list;
  mime : string;
  lines : (kind * template) list;  (** In the order they are written. *)
  marks : (style * template) list;
  inline_comments : template list;
  blocks : (block * string * string) list;
  links : part list list;
  images : part list list;
  rules : string list;
  cell : string option;
  head_cell : string option;
  apart : bool;  (** Each line of words is a paragraph. *)
  underlines : char list;  (** The signs a title is underlined with. *)
  indented : template list;
      (** What opens code that goes on as long as lines are indented. *)
  quoted : string list;
      (** What starts a quote that goes on as long as lines are indented. *)
  hidden : string list;  (** And a comment that does. *)
}

(* --- Reading a description --- *)

let ( let* ) = Result.bind

(* [value] cut where [$text], [$url] or [$file] is. *)
let parts value =
  let size = String.length value in
  let rec next from at found =
    let literal upto found =
      if upto > from then Lit (String.sub value from (upto - from)) :: found
      else found
    in
    if at >= size then List.rev (literal size found)
    else
      match
        List.find_opt
          (fun name -> Scan.has value at size ("$" ^ name))
          [ "text"; "url"; "file" ]
      with
      | Some name ->
          let past = at + 1 + String.length name in
          next past past (Slot name :: literal at found)
      | None -> next from (at + 1) found
  in
  next 0 0 []

let around value =
  match parts value with
  | [ Lit before; Slot "text" ] -> Ok { before; after = "" }
  | [ Lit before; Slot "text"; Lit after ] -> Ok { before; after }
  | _ -> Error "it should be a mark, then $text, then perhaps a closing mark"

let slotted value ~needs =
  let found = parts value in
  let rec apart = function
    | Slot _ :: Slot _ :: _ -> false
    | _ :: rest -> apart rest
    | [] -> true
  in
  match found with
  | Lit _ :: _
    when apart found
         && List.exists
              (function Slot s -> String.equal s needs | Lit _ -> false)
              found ->
      Ok found
  | _ ->
      Error (Printf.sprintf "it should have $%s, with a mark before it" needs)

let pair value =
  let size = String.length value in
  let rec find at =
    if at + 5 > size then Error "it should be an opening, ... and a closing"
    else if Scan.has value at size " ... " then
      let before = String.trim (String.sub value 0 at) in
      let after = String.trim (String.sub value (at + 5) (size - at - 5)) in
      if String.equal before "" || String.equal after "" then
        Error "it should be an opening, ... and a closing"
      else Ok (before, after)
    else find (at + 1)
  in
  find 0

let line_kinds =
  [
    ("heading1", Heading 1);
    ("heading2", Heading 2);
    ("heading3", Heading 3);
    ("heading4", Heading 4);
    ("heading5", Heading 5);
    ("heading6", Heading 6);
    ("bullet", Bullet);
    ("number", Number);
    ("task", Task);
    ("done", Done);
    ("quote", Quote);
    ("comment", Comment);
  ]

let styles =
  [
    ("bold", Bold);
    ("italic", Italic);
    ("underline", Under);
    ("strike", Struck);
    ("code", Code);
  ]

let block_kinds =
  [
    ("comment-block", Comment_block);
    ("code-block", Code_block);
    ("quote-block", Quote_block);
  ]

let extensions value =
  let all =
    List.filter
      (fun s -> not (String.equal s ""))
      (String.split_on_char ' '
         (String.map (function ',' -> ' ' | c -> c) value))
  in
  if
    (not (List.is_empty all))
    && List.for_all (String.starts_with ~prefix:".") all
  then Ok (List.map String.lowercase_ascii all)
  else Error "extensions start with a dot, as .org"

(* The signs of [value], as [= -]. *)
let signs value =
  let all =
    List.filter
      (fun s -> not (String.equal s ""))
      (String.split_on_char ' ' value)
  in
  if List.for_all (fun s -> String.length s = 1) all then
    Ok (List.map (fun s -> s.[0]) all)
  else Error "it should be signs apart, as = -"

(* How a line that opens indented code starts, or ends. *)
let opener value =
  match parts value with
  | [ Slot "text"; Lit after ] -> Ok { before = ""; after }
  | [ Lit before; Slot "text" ] -> Ok { before; after = "" }
  | _ -> Error "it should be a mark, before or after $text"

(* The mark that a line starts with, as [.. $text]. *)
let starter value =
  match parts value with
  | [ Lit before; Slot "text" ] -> Ok before
  | _ -> Error "it should be a mark, then $text"

(* The description with what [key = value] says added. *)
let said d key value =
  if String.equal value "" then Error "it says nothing after ="
  else
    match
      ( List.assoc_opt key line_kinds,
        List.assoc_opt key styles,
        List.assoc_opt key block_kinds )
    with
    | Some kind, _, _ ->
        let* template = around value in
        Ok { d with lines = d.lines @ [ (kind, template) ] }
    | None, Some style, _ ->
        let* template = around value in
        if String.equal template.after "" then Error "a mark closes, as *$text*"
        else Ok { d with marks = d.marks @ [ (style, template) ] }
    | None, None, Some block ->
        let* before, after = pair value in
        Ok { d with blocks = d.blocks @ [ (block, before, after) ] }
    | None, None, None -> (
        match key with
        | "name" -> Ok { d with name = value }
        | "type" -> Ok { d with mime = value }
        | "extensions" ->
            let* extensions = extensions value in
            Ok { d with extensions }
        | "inline-comment" ->
            let* template = around value in
            Ok { d with inline_comments = d.inline_comments @ [ template ] }
        | "link" ->
            let* link = slotted value ~needs:"url" in
            Ok { d with links = d.links @ [ link ] }
        | "image" ->
            let* image = slotted value ~needs:"file" in
            Ok { d with images = d.images @ [ image ] }
        | "rule" -> Ok { d with rules = d.rules @ [ value ] }
        | "table" -> Ok { d with cell = Some value }
        | "table-head" -> Ok { d with head_cell = Some value }
        | "paragraphs" ->
            if String.equal value "lines" then Ok { d with apart = true }
            else Error "paragraphs may only be said to be lines"
        | "underlines" ->
            let* underlines = signs value in
            Ok { d with underlines }
        | "indented-code" ->
            let* template = opener value in
            Ok { d with indented = d.indented @ [ template ] }
        | "indented-quote" ->
            let* mark = starter value in
            Ok { d with quoted = d.quoted @ [ mark ] }
        | "indented-comment" ->
            let* mark = starter value in
            Ok { d with hidden = d.hidden @ [ mark ] }
        | _ -> Error (Printf.sprintf "there is no %S to say" key))

let nothing =
  {
    name = "";
    extensions = [];
    mime = "";
    lines = [];
    marks = [];
    inline_comments = [];
    blocks = [];
    links = [];
    images = [];
    rules = [];
    cell = None;
    head_cell = None;
    apart = false;
    underlines = [];
    indented = [];
    quoted = [];
    hidden = [];
  }

(* A value in double quotes keeps the blanks it starts and ends with. *)
let unquoted value =
  let value = String.trim value in
  let size = String.length value in
  if size >= 2 && value.[0] = '"' && value.[size - 1] = '"' then
    String.sub value 1 (size - 2)
  else value

let described text =
  let rec next number d = function
    | [] ->
        if String.equal d.name "" then Error "it has no name"
        else if List.is_empty d.extensions then Error "it has no extensions"
        else if not (String.equal d.mime "") then Ok d
        else
          let plain =
            String.map
              (function ' ' -> '-' | c -> Char.lowercase_ascii c)
              d.name
          in
          Ok { d with mime = "text/x-" ^ plain }
    | line :: rest -> (
        let line = String.trim line in
        if String.equal line "" || line.[0] = '#' then next (number + 1) d rest
        else
          let found =
            match String.index_opt line '=' with
            | None -> Error "it should be a name, = and a value"
            | Some at ->
                let key = String.trim (String.sub line 0 at) in
                let value =
                  String.sub line (at + 1) (String.length line - at - 1)
                in
                said d key (unquoted value)
          in
          match found with
          | Ok d -> next (number + 1) d rest
          | Error why -> Error (Printf.sprintf "line %d: %s" number why))
  in
  next 1 nothing (String.split_on_char '\n' text)

(* --- What a line is --- *)

(* Whether [part] is at [at], whatever the case of its letters. *)
let starts text at upto part =
  let n = String.length part in
  at + n <= upto
  &&
  let rec same i =
    i >= n
    || Char.lowercase_ascii text.[at + i] = Char.lowercase_ascii part.[i]
       && same (i + 1)
  in
  same 0

let digit c = c >= '0' && c <= '9'

type read = {
  kind : kind;
  template : template;
  start : int;  (** Of the mark, its template's blanks included. *)
  indent : int;  (** How far in the line that is. *)
  content : int;
  close : int;  (** Where the words end. *)
}

(* The line from [from] up to [upto] as [template] writes it, if it does: where
   its words are. *)
let fits text from upto kind ({ before; after } as template) =
  let at = Scan.past text Scan.is_blank from upto in
  let lead = Scan.past before (Char.equal ' ') 0 (String.length before) in
  let core = String.sub before lead (String.length before - lead) in
  let deep_enough =
    match kind with
    | Heading _ -> at - from = lead
    | Bullet | Number | Task | Done | Quote | Comment -> at - from >= lead
  in
  let content =
    match (kind, String.index_opt core '1') with
    | Number, Some one ->
        (* [1.] stands for any number. *)
        let head = String.sub core 0 one in
        let tail = String.sub core (one + 1) (String.length core - one - 1) in
        if not (starts text at upto head) then None
        else
          let first = at + String.length head in
          let digits = Scan.past text digit first upto in
          if digits > first && starts text digits upto tail then
            Some (digits + String.length tail)
          else None
    | _ ->
        if starts text at upto core then Some (at + String.length core)
        else None
  in
  match content with
  | Some content when deep_enough ->
      let start = at - lead in
      if String.equal after "" then
        let indent = start - from in
        Some { kind; template; start; indent; content; close = upto }
      else
        let ends = Scan.trimmed text from upto in
        let close = ends - String.length after in
        if close >= content && starts text close ends after then
          let indent = start - from in
          Some { kind; template; start; indent; content; close }
        else None
  | Some _ | None -> None

(* The longest mark wins, as [- [ ]] over [-]. *)
let line_of d text from upto =
  List.fold_left
    (fun found (kind, template) ->
      match fits text from upto kind template with
      | None -> found
      | Some read -> (
          match found with
          | Some best
            when String.length (String.trim best.template.before)
                 >= String.length (String.trim template.before) ->
              found
          | Some _ | None -> Some read))
    None d.lines

let is_rule d text from upto =
  let at = Scan.past text Scan.is_blank from upto in
  let line = String.sub text at (Scan.trimmed text at upto - at) in
  List.exists
    (fun rule ->
      let n = String.length rule in
      String.starts_with ~prefix:rule line
      && String.for_all
           (Char.equal rule.[n - 1])
           (String.sub line n (String.length line - n)))
    d.rules

let separators d = List.filter_map Fun.id [ d.head_cell; d.cell ]

let is_table d text from upto =
  let at = Scan.past text Scan.is_blank from upto in
  List.exists (starts text at upto) (separators d)

(* Whether [mark] starts as a tag does, as [<code]. *)
let is_tag mark =
  String.length mark > 1
  && Char.equal mark.[0] '<'
  && match mark.[1] with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false

(* The block a line opens: its kind, its marks, and where what follows its
   opening starts. An opening as [<code] goes on to its [>]. *)
let opening d text from upto =
  let at = Scan.past text Scan.is_blank from upto in
  List.find_map
    (fun (block, before, after) ->
      if not (starts text at upto before) then None
      else
        let past = at + String.length before in
        let past =
          if is_tag before && not (String.ends_with ~suffix:">" before) then
            match String.index_from_opt text past '>' with
            | Some i when i < upto -> i + 1
            | Some _ | None -> past
          else past
        in
        Some (block, before, after, past))
    d.blocks

(* --- Within a line --- *)

type region =
  | Verbatim of Scan.line * template
  | Hidden
  | Link of { address : string; words : Scan.line option; at : Scan.line }
  | Image of { file : string; description : string }

let word_char c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '\x80' .. '\xff' -> true
  | _ -> false

(* Where [mark]'s closing is, for one that opens at [at]: after words glued to
   both. A mark of one sign, the same at both ends, is not within a word. *)
let closing text from at upto { before; after } =
  let n = String.length before and m = String.length after in
  let tight = n = 1 && String.equal before after in
  if
    (not (Scan.has text at upto before))
    || at + n >= upto
    || Scan.is_space text.[at + n]
    || (tight && at > from && word_char text.[at - 1])
  then None
  else
    let rec find j =
      if j + m > upto then None
      else if
        Scan.has text j upto after
        && (not (Scan.is_space text.[j - 1]))
        && not (tight && j + m < upto && word_char text.[j + m])
      then Some (if m > 1 && String.equal before after then last j else j)
      else find (j + 1)
    (* Of a run of one sign, as the five of bold in italic, the outer mark
       closes at the end. *)
    and last j =
      if
        String.for_all (Char.equal after.[0]) after
        && j + m < upto
        && text.[j + m] = after.[0]
      then last (j + 1)
      else j
    in
    find (at + n + 1)

(* The template [parts] at [at]: where it ends, and what is in each slot. *)
let matched text at upto parts =
  let rec find from part =
    if from + String.length part > upto then None
    else if starts text from upto part then Some from
    else find (from + 1) part
  in
  let closing = match List.rev parts with Lit last :: _ -> last | _ -> "" in
  let rec next at slots = function
    | [] -> Some (at, slots)
    | Lit part :: rest ->
        if starts text at upto part then
          next (at + String.length part) slots rest
        else None
    | Slot name :: (Lit part :: _ as rest) -> (
        match find at part with
        | Some stop when stop > at ->
            let inside = String.sub text at (stop - at) in
            let rec holds i =
              i + String.length closing <= String.length inside
              && (Scan.has inside i (String.length inside) closing
                 || holds (i + 1))
            in
            if
              (not (String.equal closing ""))
              && (not (String.equal closing part))
              && holds 0
            then None
            else
              next stop ((name, { Scan.from = at; upto = stop }) :: slots) rest
        | Some _ | None -> None)
    | [ Slot name ] ->
        let stop = Scan.trimmed text at upto in
        if stop > at then
          Some (upto, (name, { Scan.from = at; upto = stop }) :: slots)
        else None
    | Slot _ :: Slot _ :: _ -> None
  in
  (* A text that opens the template holds no other opening, as the one of
     [`$text <$url>`_] after a [`word`]. *)
  let opens_again (_, slots) =
    match (parts, List.assoc_opt "text" slots) with
    | Lit opening :: Slot "text" :: _, Some (words : Scan.line) ->
        String.length opening = 1
        && String.contains
             (String.sub text words.from (words.upto - words.from))
             opening.[0]
    | _ -> false
  in
  Option.bind (next at [] parts) (fun found ->
      if opens_again found then None else Some found)

(* The scheme that the mark before an address ends with, as [http://] of
   [http://$url[$text]]: it is of the address too. *)
let scheme = function
  | Lit before :: Slot "url" :: _ when String.ends_with ~suffix:"://" before ->
      let size = String.length before in
      let rec start i =
        if i > 0 then
          match before.[i - 1] with
          | 'a' .. 'z' | 'A' .. 'Z' -> start (i - 1)
          | _ -> i
        else i
      in
      let at = start (size - 3) in
      String.sub before at (size - at)
  | _ -> ""

(* A template with no mark at its end is read only as a line of its own. *)
let ends_open parts =
  match List.rev parts with Slot _ :: _ -> true | Lit _ :: _ | [] -> false

let target name =
  let lower = String.lowercase_ascii name in
  if String.starts_with ~prefix:"www." lower then "http://" ^ name else name

(* The file a picture names, without what may be said of its size. *)
let file_of name =
  let name = String.trim name in
  match String.index_opt name '?' with
  | Some i -> String.sub name 0 i
  | None -> name

(* The parts of a line that no mark is read in, each with where it ends, and
   the line with them blanked out. *)
let protected d (r : Scan.reading) { Scan.from; upto } =
  let text = r.text in
  let mask = Bytes.of_string (Scan.sub r from upto) in
  let regions = Hashtbl.create 4 in
  let slot name slots = List.assoc_opt name slots in
  (* The templates with the most to say first. *)
  let longest all =
    List.sort (fun a b -> Int.compare (List.length b) (List.length a)) all
  in
  let images = longest d.images and links = longest d.links in
  let verbatim at =
    List.find_map
      (fun (style, mark) ->
        match style with
        | Code ->
            Option.map
              (fun close ->
                let inside =
                  { Scan.from = at + String.length mark.before; upto = close }
                in
                (close + String.length mark.after, Verbatim (inside, mark)))
              (closing text from at upto mark)
        | Bold | Italic | Under | Struck -> None)
      d.marks
  in
  let comment at =
    List.find_map
      (fun { before; after } ->
        (* Not the two slashes of an address. *)
        if
          (not (Scan.has text at upto before))
          || (at > from && text.[at - 1] = ':')
        then None
        else if String.equal after "" then Some (upto, Hidden)
        else
          let rec find j =
            if j + String.length after > upto then None
            else if Scan.has text j upto after then
              Some (j + String.length after, Hidden)
            else find (j + 1)
          in
          find (at + String.length before))
      d.inline_comments
  in
  let first = Scan.past text Scan.is_blank from upto in
  (* A template with an open end is tried only where the line starts. *)
  let matched at parts =
    if ends_open parts && at <> first then None else matched text at upto parts
  in
  let image at =
    List.find_map
      (fun parts ->
        match matched at parts with
        | Some (ends, slots) -> (
            match slot "file" slots with
            | Some file ->
                let file = file_of (Scan.sub r file.from file.upto) in
                if not (Scan.is_image file) then None
                else
                  let description =
                    Option.fold (slot "text" slots) ~none:""
                      ~some:(fun (s : Scan.line) -> Scan.sub r s.from s.upto)
                  in
                  Some (ends, Image { file; description })
            | None -> None)
        | None -> None)
      images
  in
  let link at =
    List.find_map
      (fun parts ->
        match matched at parts with
        | Some (ends, slots) ->
            Option.bind (slot "url" slots) (fun (url : Scan.line) ->
                let written = String.trim (Scan.sub r url.from url.upto) in
                let before = scheme parts in
                if
                  String.contains written '<'
                  || String.contains written '>'
                  || (not (String.equal before ""))
                     && String.exists Scan.is_blank written
                then None
                else
                  let address =
                    if String.equal before "" then target written
                    else before ^ written
                  in
                  let words = slot "text" slots in
                  (* Shown alone, an address has its scheme. *)
                  let shown =
                    { url with Scan.from = url.from - String.length before }
                  in
                  Some (ends, Link { address; words; at = shown }))
        | None -> None)
      links
  in
  let bare at =
    Option.map
      (fun (ends, address) ->
        let at = { Scan.from = at; upto = ends } in
        (ends, Link { address; words = None; at }))
      (Scan.bare_address text from at upto)
  in
  let rec next at =
    if at < upto then
      match
        List.find_map
          (fun read -> read at)
          [ verbatim; comment; image; link; bare ]
      with
      | Some (ends, region) ->
          Hashtbl.replace regions at (ends, region);
          Bytes.fill mask (at - from) (ends - at) '\001';
          next ends
      | None -> next (at + 1)
  in
  next from;
  (regions, Bytes.to_string mask)

let is_on (style : Page.style) = function
  | Bold -> style.bold
  | Italic -> style.italic
  | Under -> style.underline
  | Struck -> style.struck
  | Code -> style.code

let inline d (r : Scan.reading) ({ Scan.from; upto } as line) =
  let regions, mask = protected d r line in
  let found = ref [] and words = Buffer.create 64 in
  let flush style =
    if Buffer.length words > 0 then (
      found := Page.Words (style, Buffer.contents words) :: !found;
      Buffer.clear words)
  in
  let put one = found := one :: !found in
  (* The longest opening first, as [**] before [*]. *)
  let marks =
    List.sort
      (fun (_, a) (_, b) ->
        Int.compare (String.length b.before) (String.length a.before))
      (List.filter
         (fun (style, _) ->
           match style with
           | Code -> false
           | Bold | Italic | Under | Struck -> true)
         d.marks)
  in
  let marked style kind =
    let note mark at ends = r.marks <- (mark, at, ends) :: r.marks in
    match kind with
    | Bold ->
        ( { style with Page.bold = true },
          Some (note Source.Bold),
          fun (l : Source.look) -> { l with bold = true } )
    | Italic ->
        ( { style with italic = true },
          Some (note Source.Italic),
          fun l -> { l with italic = true } )
    | Struck -> ({ style with struck = true }, Some (note Source.Struck), Fun.id)
    | Under -> ({ style with underline = true }, None, Fun.id)
    | Code -> ({ style with code = true }, Some (note Source.Code), Fun.id)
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
          let opened =
            List.find_map
              (fun (kind, mark) ->
                if is_on style kind then None
                else
                  Option.map
                    (fun close -> (kind, mark, base + close))
                    (closing mask 0 (at - base) (upto - base) mark))
              marks
          in
          match opened with
          | Some (kind, mark, close) ->
              flush style;
              let inside = at + String.length mark.before in
              let ends = close + String.length mark.after in
              Scan.mute r at inside;
              Scan.mute r close ends;
              let inner, note, look = marked style kind in
              Option.iter (fun note -> note at ends) note;
              Scan.paint r inside close look;
              run seen inner inside close;
              run seen style ends upto
          | None ->
              Buffer.add_char words r.text.[at];
              run seen style (at + 1) upto)
  and shown style at ends = function
    | Verbatim (inside, _) ->
        Scan.mute r at inside.from;
        Scan.mute r inside.upto ends;
        Scan.paint r inside.from inside.upto (fun l -> { l with fixed = true });
        r.marks <- (Source.Code, at, ends) :: r.marks;
        put
          (Page.Words
             ({ style with code = true }, Scan.sub r inside.from inside.upto))
    | Hidden -> Scan.mute r at ends
    | Image { file; description } ->
        Scan.mute r at ends;
        put (Page.Picture { file; description })
    | Link { address; words = label; at = url } ->
        let linked = { style with link = Some address } in
        let shown = Option.value label ~default:url in
        Scan.mute r at ends;
        Scan.paint r shown.from shown.upto (fun l ->
            { l with muted = false; link = true });
        if Option.is_none label then
          put (Page.Words (linked, Scan.sub r url.from url.upto))
        else (
          (* A link's words may be marked. *)
          run
            (Scan.sub r shown.from shown.upto, shown.from)
            linked shown.from shown.upto;
          flush linked)
  in
  run (mask, from) Page.plain from upto;
  List.rev !found

(* The words of several lines, a space between them. *)
let flowed d (r : Scan.reading) lines =
  List.concat
    (List.mapi
       (fun i { Scan.from; upto } ->
         let from = Scan.past r.text Scan.is_blank from upto in
         let words =
           inline d r { from; upto = Scan.trimmed r.text from upto }
         in
         if i = 0 || List.is_empty words then words
         else Page.Words (Page.plain, " ") :: words)
       lines)

(* --- Tables --- *)

type row = Rule_row | Cells of bool * Page.inline list list

let row d (r : Scan.reading) ({ Scan.from; upto } as line) =
  let text = r.text in
  let at = Scan.past text Scan.is_blank from upto in
  let ends = Scan.trimmed text at upto in
  Scan.paint r at upto (fun look -> { look with fixed = true });
  if
    Scan.past text (fun c -> String.contains "|-+: " c) at ends = ends
    && String.contains (String.sub text at (ends - at)) '-'
  then (
    Scan.mute r at upto;
    Rule_row)
  else
    let _, mask = protected d r line in
    let separator i =
      List.find_opt
        (Scan.has mask (i - from) (String.length mask))
        (separators d)
    in
    let is_head sep =
      Option.fold d.head_cell ~none:false ~some:(String.equal sep)
    in
    (* [sep] is before the cell that starts at [first]. *)
    let rec cells sep first i found heads =
      let cell upto =
        let start = Scan.past text Scan.is_blank first upto in
        inline d r { from = start; upto = Scan.trimmed text start upto }
      in
      match if i < ends then separator i else None with
      | Some next ->
          let past = i + String.length next in
          Scan.mute r i past;
          let found, heads =
            match sep with
            | Some sep -> (cell i :: found, heads && is_head sep)
            | None -> (found, heads)
          in
          cells (Some next) past past found heads
      | None ->
          if i < ends then cells sep first (i + 1) found heads
          else
            (* What follows the last separator is a cell if it says
               anything. *)
            let found, heads =
              match sep with
              | Some sep when Scan.past text Scan.is_blank first ends < ends ->
                  (cell ends :: found, heads && is_head sep)
              | Some _ | None -> (found, heads)
            in
            Cells (heads && not (List.is_empty found), List.rev found)
    in
    cells None at at [] true

let table d r lines : Page.block =
  let rows = List.map (row d r) lines in
  (* A rule under the first rows makes them head the table. *)
  let rec split heads = function
    | Cells (head, cells) :: rest when head && List.is_empty heads ->
        split [ cells ] rest
    | Cells (_, cells) :: Rule_row :: rest when List.is_empty heads ->
        split [ cells ] rest
    | rest -> (heads, rest)
  in
  let heads, rest = split [] rows in
  let body =
    List.filter_map
      (function Cells (_, cells) -> Some cells | Rule_row -> None)
      rest
  in
  let columns =
    List.fold_left
      (fun most cells -> Int.max most (List.length cells))
      0 (heads @ body)
  in
  let padded cells =
    List.init columns (fun i -> Option.value (List.nth_opt cells i) ~default:[])
  in
  Table
    {
      aligns = List.init columns (fun _ -> Page.Left);
      heads = (match heads with cells :: _ -> padded cells | [] -> []);
      rows = List.map padded body;
    }

(* --- Blocks --- *)

type item =
  | Line of Scan.line
  | Fenced of Scan.line list  (** As code. *)
  | Quoted of item list
  | Titled of int * Scan.line  (** Its level, and its words. *)

(* How deep in quotes and lists the reading may go. *)
let deepest = 32

(* Where [part] first is, from [at] on. *)
let rec found_at text at upto part =
  if at + String.length part > upto then None
  else if starts text at upto part then Some at
  else found_at text (at + 1) upto part

(* Where [closer] ends the line from [from] up to [upto], if it does. One that
   is a bracket, as []], ends it only where no other of the line opens it. *)
let ending text from upto ~before closer =
  let ends = Scan.trimmed text from upto in
  let at = ends - String.length closer in
  let count c =
    let rec next i n =
      if i >= ends then n
      else next (i + 1) (if Char.equal text.[i] c then n + 1 else n)
    in
    next from 0
  in
  if at < from || not (starts text at ends closer) then None
  else if
    String.length closer = 1
    && String.length before > 0
    && count closer.[0] <= count before.[String.length before - 1]
  then None
  else Some at

(* The sign that the line from [from] up to [upto] is all of, if it is one
   that titles are underlined with, and how many there are. *)
let adornment d text from upto =
  let ends = Scan.trimmed text from upto in
  if ends - from < 2 || not (List.mem text.[from] d.underlines) then None
  else if Scan.past text (Char.equal text.[from]) from ends < ends then None
  else Some (text.[from], ends - from)

(* How many characters, not bytes, are from [from] up to [upto]. *)
let width_of text from upto =
  let rec next i n =
    if i >= upto then n
    else next (i + 1) (if Char.code text.[i] land 0xC0 = 0x80 then n else n + 1)
  in
  next from 0

(* Whether the line is a picture's, which a comment's mark may start too. *)
let pictured d text from upto =
  let at = Scan.past text Scan.is_blank from upto in
  List.exists
    (fun parts ->
      match matched text at upto parts with
      | Some (_, slots) -> (
          match List.assoc_opt "file" slots with
          | Some (file : Scan.line) ->
              Scan.is_image
                (file_of (String.sub text file.from (file.upto - file.from)))
          | None -> false)
      | None -> false)
    d.images

(* How [line] opens indented code, if it does: what of it is still said. *)
let indented_opening d text { Scan.from; upto } =
  let at = Scan.past text Scan.is_blank from upto in
  let ends = Scan.trimmed text at upto in
  let comment =
    match line_of d text from upto with
    | Some { kind = Comment; _ } -> true
    | Some _ | None -> false
  in
  List.find_map
    (fun { before; after } ->
      if not (String.equal before "") then
        if starts text at upto before then Some None else None
      else
        let mark = ends - String.length after in
        if comment || mark < at || not (starts text mark ends after) then None
        else if mark = at then Some None
        else if Scan.is_blank text.[mark - 1] then
          Some (Some { Scan.from; upto = mark })
        else Some (Some { Scan.from; upto = ends - 1 }))
    d.indented

(* The lines as items, comments' blocks left out. A block with no closing is
   not one: its opening is words. *)
let gathered d (r : Scan.reading) lines =
  let text = r.text in
  let mute from upto = Scan.mute r from upto in
  let said ({ Scan.from; upto } as line) =
    if Scan.is_blank_line r line || from >= upto then [] else [ line ]
  in
  (* Where [closer] is on the line that opens its block, from [past] on. *)
  let same_line block ~before closer past upto =
    match block with
    | Comment_block | Code_block -> found_at text past upto closer
    | Quote_block -> ending text past upto ~before closer
  in
  let later_line block ~before closer { Scan.from; upto } =
    match block with
    | Comment_block -> found_at text from upto closer
    | Code_block | Quote_block ->
        let at = Scan.past text Scan.is_blank from upto in
        if starts text at upto closer then Some at
        else ending text from upto ~before closer
  in
  (* The lines before the one with the closer, that one and where it has it,
     and those after. Blocks of the same marks may be within. *)
  let closed block ~before closer rest =
    let rec until within inside = function
      | [] -> None
      | ({ Scan.from; upto } as line) :: rest -> (
          match later_line block ~before closer line with
          | Some at when within = 0 -> Some (List.rev inside, line, at, rest)
          | Some _ -> until (within - 1) (line :: inside) rest
          | None ->
              let opens =
                match opening d text from upto with
                | Some (_, other, _, past) ->
                    String.equal other before
                    && Option.is_none (same_line block ~before closer past upto)
                | None -> false
              in
              until (if opens then within + 1 else within) (line :: inside) rest
          )
    in
    until 0 [] rest
  in
  (* The styles of the titles met, the first being of level 1. *)
  let styles = ref [] in
  let level style =
    let rec place i = function
      | [] ->
          styles := !styles @ [ style ];
          i
      | (sign, over) :: rest ->
          let found, overlined = style in
          if Char.equal sign found && Bool.equal over overlined then i
          else place (i + 1) rest
    in
    Int.min 6 (place 1 !styles)
  in
  let worded { Scan.from; upto } =
    from < upto
    && (not (Scan.is_blank_line r { from; upto }))
    && Option.is_none (adornment d text from upto)
  in
  (* A title that [line] starts, and the lines that are left. *)
  let titled ({ Scan.from; upto } as line) rest =
    let long_enough (title : Scan.line) size =
      size >= 4
      || size
         >= width_of text title.from (Scan.trimmed text title.from title.upto)
    in
    match (adornment d text from upto, rest) with
    | Some (sign, size), title :: (under : Scan.line) :: rest
      when worded title && long_enough title size -> (
        match adornment d text under.from under.upto with
        | Some (other, _) when Char.equal sign other ->
            mute from upto;
            mute under.from under.upto;
            Some (Titled (level (sign, true), title), rest)
        | Some _ | None -> None)
    | None, (under : Scan.line) :: rest
      when worded line && not (Scan.is_blank text.[from]) -> (
        let comment =
          match line_of d text from upto with
          | Some { kind = Comment; _ } -> true
          | Some _ | None -> false
        in
        match adornment d text under.from under.upto with
        | Some (sign, size) when (not comment) && long_enough line size ->
            mute under.from under.upto;
            Some (Titled (level (sign, false), line), rest)
        | Some _ | None -> None)
    | _ -> None
  in
  let indent { Scan.from; upto } =
    Scan.past text Scan.is_blank from upto - from
  in
  (* The lines indented further than [depth], blank ones among them, and what
     follows. *)
  let body depth lines =
    let rec gather found blank = function
      | line :: rest when Scan.is_blank_line r line ->
          gather found (line :: blank) rest
      | line :: rest when indent line > depth ->
          gather (line :: (blank @ found)) [] rest
      | rest -> (List.rev found, List.rev_append blank rest)
    in
    let rec skip = function
      | line :: rest when Scan.is_blank_line r line -> skip rest
      | rest -> gather [] [] rest
    in
    skip lines
  in
  (* What a directive says of its code, as [:linenos:], is not of it. *)
  let rec options = function
    | ({ Scan.from; upto } as line) :: rest
      when (not (Scan.is_blank_line r line))
           && starts text (from + indent line) upto ":" ->
        mute from upto;
        options rest
    | line :: rest when Scan.is_blank_line r line -> options rest
    | rest -> rest
  in
  let code ({ Scan.from; upto } as line) rest =
    match indented_opening d text line with
    | None -> None
    | Some said -> (
        match body (indent line) rest with
        | [], _ -> None
        | inside, rest ->
            (match said with
            | None -> mute from upto
            | Some kept -> mute kept.upto upto);
            let inside =
              if Option.is_none said then options inside else inside
            in
            let least =
              List.fold_left
                (fun least line ->
                  if Scan.is_blank_line r line then least
                  else Int.min least (indent line))
                max_int inside
            in
            let dedented ({ Scan.from; upto } as line) =
              let from =
                if Scan.is_blank_line r line then upto else from + least
              in
              Scan.paint r from upto (fun l -> { l with fixed = true });
              { Scan.from; upto }
            in
            let fenced = Fenced (List.map dedented inside) in
            Some (Option.map (fun l -> Line l) said, fenced, rest))
  in
  (* [lines] without the blanks they all start with. *)
  let dedent lines =
    let least =
      List.fold_left
        (fun least line ->
          if Scan.is_blank_line r line then least
          else Int.min least (indent line))
        max_int lines
    in
    List.map
      (fun ({ Scan.from; upto } as line) ->
        let from = if Scan.is_blank_line r line then upto else from + least in
        { Scan.from; upto })
      lines
  in
  (* A comment that goes on over the lines indented under it. One naming what
     it is with [::], or a note with [[], may say something. *)
  let hidden ({ Scan.from; upto } as line) rest =
    let at = from + indent line in
    let ends = Scan.trimmed text at upto in
    let said = String.sub text at (ends - at) in
    let opens mark =
      String.equal said (String.trim mark)
      || starts text at upto mark
         && (not (String.starts_with ~prefix:(mark ^ "[") said))
         && Option.is_none (found_at text at ends "::")
    in
    if not (List.exists opens d.hidden) then None
    else
      match body (indent line) rest with
      | [], _ -> None
      | inside, rest ->
          List.iter (fun { Scan.from; upto } -> mute from upto) (line :: inside);
          Some rest
  in
  (* The words of a quote that starts on [line], and the lines that are
     left. *)
  let quoted ({ Scan.from; upto } as line) rest =
    let at = from + indent line in
    List.find_map
      (fun mark ->
        if not (starts text at upto mark) then None
        else
          let past = at + String.length mark in
          mute from past;
          let inside, rest = body (indent line) rest in
          Some (said { Scan.from = past; upto } @ dedent (options inside), rest))
      d.quoted
  in
  (* What a picture's line is followed by to say how it is shown. *)
  let rec unsaid depth = function
    | ({ Scan.from; upto } as line) :: rest
      when (not (Scan.is_blank_line r line))
           && indent line > depth
           && starts text (from + indent line) upto ":" ->
        mute from upto;
        unsaid depth rest
    | rest -> rest
  in
  let rec next depth found = function
    | [] -> List.rev found
    | line :: rest -> (
        match titled line rest with
        | Some (item, rest) -> next depth (item :: found) rest
        | None -> (
            match quoted line rest with
            | Some (inside, rest) when depth < deepest ->
                let item = Quoted (next (depth + 1) [] inside) in
                next depth (item :: found) rest
            | Some _ | None -> (
                match code line rest with
                | Some (said, item, rest) ->
                    next depth (item :: (Option.to_list said @ found)) rest
                | None -> (
                    match hidden line rest with
                    | Some rest -> next depth found rest
                    | None -> plain depth found line rest))))
  and plain depth found ({ Scan.from; upto } as line) rest =
    match block depth line rest with
    | Some (item, rest) ->
        next depth
          (Option.fold item ~none:found ~some:(fun i -> i :: found))
          rest
    | None -> (
        match line_of d text from upto with
        | Some { kind = Comment; _ } when not (pictured d text from upto) ->
            mute from upto;
            next depth found rest
        | Some
            {
              kind = Heading _ | Bullet | Number | Task | Done | Quote | Comment;
              _;
            }
        | None ->
            let rest =
              if (not (List.is_empty d.indented)) && pictured d text from upto
              then unsaid (indent line) rest
              else rest
            in
            next depth (Line line :: found) rest)
  (* The block that [line] opens, if it does and it closes, and the lines that
     are left. *)
  and block depth { Scan.from; upto } rest =
    match opening d text from upto with
    | None -> None
    | Some (Quote_block, _, _, _) when depth >= deepest -> None
    | Some (kind, before, closer, past) -> (
        let width = String.length closer in
        let made inside =
          match kind with
          | Comment_block ->
              List.iter (fun { Scan.from; upto } -> mute from upto) inside;
              None
          | Code_block ->
              List.iter
                (fun { Scan.from; upto } ->
                  Scan.paint r from upto (fun l -> { l with fixed = true }))
                inside;
              Some (Fenced inside)
          | Quote_block -> Some (Quoted (next (depth + 1) [] inside))
        in
        match same_line kind ~before closer past upto with
        | Some at ->
            mute from past;
            mute at (at + width);
            let item = made [ { Scan.from = past; upto = at } ] in
            Some (item, said { Scan.from = at + width; upto } @ rest)
        | None -> (
            match closed kind ~before closer rest with
            | None -> None
            | Some (inside, last, at, rest) ->
                mute from past;
                mute at (at + width);
                (* What a quote says starts after its opening; a code's there
                   names its language. *)
                let first =
                  match kind with
                  | Quote_block -> said { Scan.from = past; upto }
                  | Comment_block | Code_block ->
                      mute past upto;
                      []
                in
                let tail = said { Scan.from = last.from; upto = at } in
                let item = made (first @ inside @ tail) in
                Some
                  ( item,
                    said { Scan.from = at + width; upto = last.upto } @ rest )))
  in
  next 0 [] lines

type shape =
  | Blank
  | Title of int * read
  | Item of read
  | Quoted_line of read
  | Ruled
  | Row
  | Text

let shape d (r : Scan.reading) ({ Scan.from; upto } as line) =
  if Scan.is_blank_line r line then Blank
  else if is_rule d r.text from upto then Ruled
  else
    match line_of d r.text from upto with
    | Some ({ kind = Heading level; _ } as read) -> Title (level, read)
    | Some ({ kind = Bullet | Number | Task | Done; _ } as read) -> Item read
    | Some ({ kind = Quote; _ } as read) -> Quoted_line read
    | Some { kind = Comment; _ } | None ->
        if is_table d r.text from upto then Row else Text

(* The lines from the first of [items] on that are of words alone, or of a
   table's, and what follows them. *)
let run_of d r ~table items =
  let taken line =
    match shape d r line with
    | Text -> not table
    | Row -> table
    | Blank | Title _ | Item _ | Quoted_line _ | Ruled -> false
  in
  let rec gather found = function
    | Line line :: rest when taken line -> gather (line :: found) rest
    | rest -> (List.rev found, rest)
  in
  gather [] items

let indent_of (r : Scan.reading) { Scan.from; upto } =
  Scan.past r.text Scan.is_blank from upto - from

(* Where the mark of a task differs from that of one done, if it is by one
   byte. *)
let tick_at d =
  let mark_of kind =
    Option.map (fun t -> t.before) (List.assoc_opt kind d.lines)
  in
  match (mark_of Task, mark_of Done) with
  | Some task, Some done_ when String.length task = String.length done_ ->
      let rec differ i found =
        if i >= String.length task then found
        else if task.[i] = done_.[i] then differ (i + 1) found
        else
          match found with
          | None -> differ (i + 1) (Some (i, task.[i], done_.[i]))
          | Some _ -> None
      in
      differ 0 None
  | _ -> None

let numbered = function Number -> true | _ -> false

(* The title on [line], whose words are from [content] up to [close]. *)
let heading d (r : Scan.reading) level { Scan.from; upto } ~content ~close :
    Page.block =
  let size : Source.size = if level = 1 then Title else Section in
  Scan.paint r from upto (fun look -> { look with size; bold = true });
  Scan.mute r from content;
  Scan.mute r close upto;
  let first = Scan.past r.text Scan.is_blank content close in
  let words =
    inline d r { from = first; upto = Scan.trimmed r.text first close }
  in
  Heading (level, words)

let rec blocks d r depth (items : item list) : Page.block list =
  match items with
  | [] -> []
  | Fenced lines :: rest ->
      let text =
        String.concat "\n"
          (List.map (fun { Scan.from; upto } -> Scan.sub r from upto) lines)
      in
      Page.Code text :: blocks d r depth rest
  | Quoted inside :: rest ->
      let block = Page.Quote (blocks d r (depth + 1) inside) in
      block :: blocks d r depth rest
  | Titled (level, line) :: rest ->
      let title = heading d r level line ~content:line.from ~close:line.upto in
      title :: blocks d r depth rest
  | Line line :: rest -> (
      match shape d r line with
      | Blank -> blocks d r depth rest
      | Ruled ->
          Scan.mute r line.from line.upto;
          Page.Rule :: blocks d r depth rest
      | Title (level, read) ->
          let title =
            heading d r level line ~content:read.content ~close:read.close
          in
          title :: blocks d r depth rest
      | Item read when depth < deepest -> list d r depth read items
      | Quoted_line _ when depth < deepest -> quote d r depth items
      | Row ->
          let lines, rest = run_of d r ~table:true items in
          let block = table d r lines in
          block :: blocks d r depth rest
      | Text | Item _ | Quoted_line _ ->
          let more, rest =
            if d.apart then ([], rest) else run_of d r ~table:false rest
          in
          let block = Page.Paragraph (flowed d r (line :: more)) in
          block :: blocks d r depth rest)

and quote d r depth items =
  let rec gather found = function
    | Line line :: rest -> (
        match shape d r line with
        | Quoted_line read ->
            Scan.mute r line.from read.content;
            let inside = { Scan.from = read.content; upto = read.close } in
            gather (Line inside :: found) rest
        | Blank | Title _ | Item _ | Ruled | Row | Text ->
            (List.rev found, Line line :: rest))
    | rest -> (List.rev found, rest)
  in
  let inside, rest = gather [] items in
  let block = Page.Quote (blocks d r (depth + 1) inside) in
  block :: blocks d r depth rest

(* The items at [first]'s indent, numbered as it is or not: each with what is
   indented under it. *)
and list d r depth (first : read) items =
  let under = function
    | Line line :: _ -> (
        (not (Scan.is_blank_line r line))
        && indent_of r line > first.indent
        &&
        match shape d r line with
        | Item read -> read.indent > first.indent
        | Blank | Title _ | Quoted_line _ | Ruled | Row | Text -> true)
    | (Fenced _ | Quoted _ | Titled _) :: _ | [] -> false
  in
  let alike (read : read) =
    read.indent = first.indent
    && Bool.equal (numbered read.kind) (numbered first.kind)
  in
  let rec body found = function
    | (Line line as item) :: rest when Scan.is_blank_line r line ->
        (* A blank line is the item's if what follows it is. *)
        if under rest then body (item :: found) rest
        else (List.rev found, item :: rest)
    | item :: rest as all ->
        if under all then body (item :: found) rest else (List.rev found, all)
    | [] -> (List.rev found, [])
  in
  let rec each found = function
    | Line line :: rest when Scan.is_blank_line r line -> (
        (* Items apart by a blank line are of one list. *)
        match rest with
        | Line next :: _ -> (
            match shape d r next with
            | Item read when alike read -> each found rest
            | Blank | Title _ | Item _ | Quoted_line _ | Ruled | Row | Text ->
                (List.rev found, rest))
        | [] | (Fenced _ | Quoted _ | Titled _) :: _ -> (List.rev found, rest))
    | Line line :: rest as all -> (
        match shape d r line with
        | Item read when alike read ->
            Scan.mute r line.from read.content;
            let inside, after = body [] rest in
            each ((line, read, inside) :: found) after
        | Blank | Title _ | Item _ | Quoted_line _ | Ruled | Row | Text ->
            (List.rev found, all))
    | rest -> (List.rev found, rest)
  in
  let found, rest = each [] items in
  let listed =
    List.mapi
      (fun place ((line : Scan.line), read, inside) : Page.item ->
        let head = { Scan.from = read.content; upto = line.upto } in
        let task ticked : Page.mark =
          match tick_at d with
          | Some (i, _, _) -> Task { ticked; at = read.start + i }
          | None -> Bullet
        in
        let mark : Page.mark =
          match read.kind with
          | Number -> Number (place + 1)
          | Task -> task false
          | Done -> task true
          | Heading _ | Bullet | Quote | Comment -> Bullet
        in
        let more, inside = run_of d r ~table:false inside in
        let lines = head :: more in
        let words = flowed d r lines in
        { mark; blocks = Page.Paragraph words :: blocks d r (depth + 1) inside })
      found
  in
  Page.List listed :: blocks d r depth rest

let read d text =
  let r = Scan.reading text in
  let page = blocks d r 0 (gathered d r (Scan.lines_of text)) in
  (r, page)

(* --- What the toolbar writes --- *)

let same_mark (mark : Source.mark) (other : Source.mark) =
  match (mark, other) with
  | Bold, Bold | Italic, Italic | Struck, Struck | Code, Code -> true
  | (Bold | Italic | Struck | Code), _ -> false

let is_style (mark : Source.mark) style =
  match (mark, style) with
  | Bold, Bold | Italic, Italic | Struck, Struck | Code, Code -> true
  | (Bold | Italic | Struck | Code), _ -> false

let marked d text mark ~from ~upto =
  let found =
    List.fold_left
      (fun found (kind, first, last) ->
        if not (same_mark mark kind && first <= from && upto <= last) then found
        else
          match found with
          | Some (f, l) when l - f <= last - first -> found
          | Some _ | None -> Some (first, last))
      None (fst (read d text)).marks
  in
  Option.bind found (fun (first, last) ->
      List.find_map
        (fun (style, { before; after }) ->
          let n = String.length before and m = String.length after in
          if
            is_style mark style
            && Scan.has text first last before
            && Scan.has text (last - m) last after
          then
            Some
              ( ({ from = first; upto = last; look = Source.plain }
                  : Source.span),
                n,
                m )
          else None)
        d.marks)

let line d text at ends : Syntax.line =
  let indent = Scan.past text Scan.is_blank at ends - at in
  let plain : Syntax.line =
    { indent; kind = Text; content = at + indent; close = ends; closed = ends }
  in
  match line_of d text at ends with
  | None | Some { kind = Comment; _ } -> plain
  | Some { kind; start; content; close; template; indent = _ } ->
      let closed = close + String.length template.after in
      let kind : Syntax.paragraph =
        match kind with
        | Heading n -> Heading n
        | Bullet -> Bullets
        | Number -> Numbers
        | Task | Done -> Tasks
        | Quote -> Quote
        | Comment -> Text
      in
      let content, close =
        match kind with
        | Heading _ ->
            let content = Scan.past text Scan.is_blank content close in
            (content, Scan.trimmed text content close)
        | Text | Bullets | Numbers | Tasks | Quote -> (content, close)
      in
      { indent = start - at; kind; content; close; closed }

let kind_of : Syntax.paragraph -> kind option = function
  | Text -> None
  | Heading n -> Some (Heading n)
  | Bullets -> Some Bullet
  | Numbers -> Some Number
  | Tasks -> Some Task
  | Quote -> Some Quote

let template_of d paragraph =
  Option.bind (kind_of paragraph) (fun kind ->
      List.find_map
        (fun (of_, template) ->
          let same =
            match (of_, kind) with
            | Heading a, Heading b -> a = b
            | Bullet, Bullet | Number, Number | Task, Task | Quote, Quote ->
                true
            | (Heading _ | Bullet | Number | Task | Done | Quote | Comment), _
              ->
                false
          in
          if same then Some template else None)
        d.lines)

(* [before] with its [1] as [number]. *)
let with_number before number =
  match String.index_opt before '1' with
  | Some one ->
      String.sub before 0 one ^ Int.to_string number
      ^ String.sub before (one + 1) (String.length before - one - 1)
  | None -> before

let prefix d (paragraph : Syntax.paragraph) place =
  match template_of d paragraph with
  | None -> ("", "")
  | Some { before; after } ->
      let before =
        match paragraph with
        | Numbers -> with_number before (place + 1)
        | Text | Heading _ | Bullets | Tasks | Quote -> before
      in
      (before, after)

let next_marker d (kind : Syntax.paragraph) marker =
  match kind with
  | Text | Heading _ -> None
  | Bullets | Quote -> Some marker
  | Tasks -> Option.map (fun t -> t.before) (template_of d Tasks)
  | Numbers -> (
      let size = String.length marker in
      let first = Scan.past marker (fun c -> not (digit c)) 0 size in
      let last = Scan.past marker digit first size in
      match int_of_string_opt (String.sub marker first (last - first)) with
      | Some n ->
          Some
            (String.sub marker 0 first
            ^ Int.to_string (n + 1)
            ^ String.sub marker last (size - last))
      | None -> Some marker)

let task_at d text byte =
  match tick_at d with
  | Some (_, open_, ticked)
    when byte >= 0
         && byte < String.length text
         && (text.[byte] = open_
            || Char.lowercase_ascii text.[byte] = Char.lowercase_ascii ticked)
    ->
      let by = if text.[byte] = open_ then ticked else open_ in
      Ok (String.mapi (fun i c -> if i = byte then by else c) text)
  | Some _ | None -> Error ()

(* The first template with words and an address, as the toolbar writes it. *)
let link d =
  List.find_opt
    (fun parts ->
      List.exists
        (function Slot s -> String.equal s "text" | Lit _ -> false)
        parts)
    d.links
  |> Option.map (fun parts ~shown ~address ->
      let parts =
        match (scheme parts, parts) with
        | "", _ -> parts
        | written, Lit before :: rest
          when String.starts_with ~prefix:written address ->
            Lit
              (String.sub before 0
                 (String.length before - String.length written))
            :: rest
        | _, _ -> parts
      in
      let made, words, target =
        List.fold_left
          (fun (made, words, target) part ->
            let at = String.length made in
            match part with
            | Lit l -> (made ^ l, words, target)
            | Slot "text" -> (made ^ shown, at, target)
            | Slot _ -> (made ^ address, words, at))
          ("", 0, 0) parts
      in
      (made, words, target))

let image d =
  match d.images with
  | [] -> None
  | parts :: _ ->
      Some
        (fun ~description ~file ->
          let described =
            List.exists
              (function Slot s -> String.equal s "text" | Lit _ -> false)
              parts
          in
          let made =
            String.concat ""
              (List.map
                 (function
                   | Lit l -> l | Slot "text" -> description | Slot _ -> file)
                 parts)
          in
          if described then made else description ^ made)

let new_table d =
  Option.map
    (fun cell ->
      match d.head_cell with
      | Some head ->
          ( Printf.sprintf
              "%s Heading %s Heading %s\n%s Cell    %s Cell    %s\n" head head
              head cell cell cell,
            String.length head + 1 )
      | None ->
          ( Printf.sprintf
              "%s Heading %s Heading %s\n\
               %s---------+---------%s\n\
               %s Cell    %s Cell    %s\n"
              cell cell cell cell cell cell cell cell,
            String.length cell + 1 ))
    d.cell

let delimiter d mark =
  List.find_map
    (fun (style, { before; after }) ->
      if is_style mark style then Some (before, after) else None)
    d.marks

let syntax (d : description) : Syntax.t =
  {
    name = d.name;
    extensions = d.extensions;
    mime = d.mime;
    page = (fun text -> snd (read d text));
    spans = (fun text -> Source.runs (fst (read d text)).looks);
    marked = marked d;
    task_at = task_at d;
    delimiter = delimiter d;
    line = line d;
    prefix = prefix d;
    next_marker = next_marker d;
    list_end = "";
    offers =
      (function
      | Text -> true
      | paragraph -> Option.is_some (template_of d paragraph));
    link = link d;
    image = image d;
    table = new_table d;
  }

let of_string text = Result.map syntax (described text)
