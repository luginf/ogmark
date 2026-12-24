module D = Guitype.Drawing

type act = Follow of string | Tick of int
type target = { word : int option; act : act option }
type measure = bold:bool -> face:D.face -> size:float -> string -> float

(* What is between a word and the one before it, when they are copied. *)
type gap = Joined | Spaced | Lined | Parted
type heading = { level : int; title : string; top : float }

type word = {
  left : float;
  width : float;
  top : float;  (** Of its line. *)
  line : float;  (** Its line's height. *)
  size : float;
  text : string;
  style : Page.style;
  muted : bool;
  gap : gap;
}

type t = {
  words : word array;
  under : target D.t list;  (** What is not words, in order. *)
  height : float;
  kept : (float * float) list;
      (** What a page's end may not part, from its top to its bottom. *)
  headings : heading list;
}

let height t = t.height
let headings t = t.headings

(* In ems: how wide a column is read well, the room around it, and what is
   between two blocks. *)
let column = 38.
let margin = 2.
let between = 0.75
let leading = 1.5
let title = 1.8
let section = 1.2
let muted_color : D.color = Mixed (Document_text, Document, 0.4)
let faint : D.color = Mixed (Document, Document_text, 0.07)
let hairline : D.color = Mixed (Document, Document_text, 0.15)
let selection : D.color = Mixed (Document, Highlight, 0.35)

let face (style : Page.style) : D.face =
  if style.code then Fixed else if style.italic then Italic else Regular

(* Words that no space parts, or a picture on a line of its own. *)
type part =
  | Unit of (Page.style * string) list
  | New_line
  | Shown of { file : string; description : string }

let parts ~bold inlines =
  let embolden (style : Page.style) =
    if bold then { style with Page.bold = true } else style
  in
  (* [unit], the one being made, its pieces last first. *)
  let close unit parts =
    if List.is_empty unit then parts else Unit (List.rev unit) :: parts
  in
  let unit, parts =
    List.fold_left
      (fun (unit, parts) (inline : Page.inline) ->
        match inline with
        | Break -> ([], New_line :: close unit parts)
        | Picture { file; description } ->
            ([], Shown { file; description } :: close unit parts)
        | Words (style, text) -> (
            let style = embolden style in
            let add word unit =
              if String.equal word "" then unit else (style, word) :: unit
            in
            match
              String.split_on_char ' '
                (String.map (function '\n' | '\t' -> ' ' | c -> c) text)
            with
            | [] -> (unit, parts)
            | first :: rest ->
                List.fold_left
                  (fun (unit, parts) word -> (add word [], close unit parts))
                  (add first unit, parts)
                  rest))
      ([], []) inlines
  in
  List.rev (close unit parts)

(* Where each character of a text starts, and its end. *)
let boundaries text =
  let size = String.length text in
  let rec next at found =
    if at >= size then List.rev (size :: found)
    else
      next
        (at + Uchar.utf_decode_length (String.get_utf_8_uchar text at))
        (at :: found)
  in
  Array.of_list (next 0 [])

(* A text in pieces no wider than [width], each of one character or more. *)
let split ~wide ~width text =
  let ends = boundaries text in
  let last = Array.length ends - 1 in
  let piece from upto =
    String.sub text ends.(from) (ends.(upto) - ends.(from))
  in
  let rec next from found =
    if from >= last then List.rev found
    else
      (* [low] fits, [high] does not. *)
      let rec search low high =
        if high - low <= 1 then low
        else
          let middle = (low + high) / 2 in
          if wide (piece from middle) <= width then search middle high
          else search low middle
      in
      let upto =
        if wide (piece from last) <= width then last else search (from + 1) last
      in
      next upto (piece from upto :: found)
  in
  next 0 []

let same_style (a : Page.style) (b : Page.style) =
  a.bold = b.bold && a.italic = b.italic && a.code = b.code
  && a.struck = b.struck && a.underline = b.underline
  && Option.equal String.equal a.link b.link

(* A page measures thousands of words, and each measure may ask the system. A
   text is as wide as its characters, as Haiku draws them, without kerning: so
   only each character is asked. *)
let remembered (measure : measure) : measure =
  let texts = Hashtbl.create 4096 and characters = Hashtbl.create 512 in
  let kept table asked find =
    match Hashtbl.find_opt table asked with
    | Some width -> width
    | None ->
        let width = find () in
        Hashtbl.add table asked width;
        width
  in
  fun ~bold ~face ~size text ->
    kept texts (bold, face, size, text) (fun () ->
        let rec sum at total =
          if at >= String.length text then total
          else
            let long =
              Uchar.utf_decode_length (String.get_utf_8_uchar text at)
            in
            let one = String.sub text at long in
            let width =
              kept characters (bold, face, size, one) (fun () ->
                  measure ~bold ~face ~size one)
            in
            sum (at + long) (total +. width)
        in
        sum 0 0.)

let set ?(tall = Float.infinity) ?(column = column) ?(margin = margin)
    ~(measure : measure) ~picture ~width ~em page =
  let words = ref [] and under = ref [] and kept = ref [] in
  let headings = ref [] in
  let show shape = under := shape :: !under in
  let keep top bottom = kept := (top, bottom) :: !kept in
  let wide ~size (style : Page.style) text =
    measure ~bold:style.bold ~face:(face style) ~size text
  in
  let box left top right bottom : D.rect = { left; top; right; bottom } in
  let space size = measure ~bold:false ~face:Regular ~size " " in
  let unit_width ~size pieces =
    List.fold_left
      (fun sum (style, text) -> sum +. wide ~size style text)
      0. pieces
  in
  (* Sets a paragraph's parts from [top], and is where it ends. *)
  let flow ?(align = Page.Left) ?(muted = false) ?(gap = Parted) ~size ~left
      ~width ~top parts =
    let line = Float.round (size *. leading) in
    let commit ~top ~filled placed =
      let shift =
        match align with
        | Page.Left -> 0.
        | Center -> (width -. filled) /. 2.
        | Right -> width -. filled
      in
      if not (List.is_empty placed) then keep top (top +. line);
      List.iter
        (fun (x, w, style, text, gap) ->
          words :=
            {
              left = left +. shift +. x;
              width = w;
              top;
              line;
              size;
              text;
              style;
              muted;
              gap;
            }
            :: !words)
        (List.rev placed)
    in
    (* [x] is where the line's words end, [placed] its words, last first, and
       [gap] what comes before the next one. *)
    let rec next ~top ~x ~placed ~gap = function
      | [] ->
          commit ~top ~filled:x placed;
          if x > 0. then top +. line else top
      | New_line :: rest ->
          commit ~top ~filled:x placed;
          next ~top:(top +. line) ~x:0. ~placed:[] ~gap:Lined rest
      | Shown { file; description } :: rest -> (
          match (picture file : D.picture option) with
          | None ->
              let described =
                Unit
                  [
                    ( {
                        Page.bold = false;
                        italic = true;
                        code = false;
                        struck = false;
                        underline = false;
                        link = None;
                      },
                      if String.equal description "" then file else description
                    );
                  ]
              in
              next ~top ~x ~placed ~gap (described :: rest)
          | Some read ->
              commit ~top ~filled:x placed;
              let top = if x > 0. then top +. line else top in
              let scale =
                Float.min 1.
                  (Float.min (width /. read.width) (tall /. read.height))
              in
              let frame =
                box left top
                  (left +. (read.width *. scale))
                  (top +. (read.height *. scale))
              in
              show (D.picture read frame);
              keep frame.top frame.bottom;
              next
                ~top:(frame.bottom +. (em *. 0.3))
                ~x:0. ~placed:[] ~gap:Lined rest)
      | Unit pieces :: rest ->
          let w = unit_width ~size pieces in
          let start =
            match (placed, pieces) with
            | (_, _, before, _, _) :: _, (after, _) :: _
              when x > 0. && same_style before after ->
                (* Drawn as one text, its space the style's own. *)
                x +. wide ~size after " "
            | _ -> if x > 0. then x +. space size else 0.
          in
          if x > 0. && start +. w > width then (
            commit ~top ~filled:x placed;
            next ~top:(top +. line) ~x:0. ~placed:[] ~gap (Unit pieces :: rest))
          else if w > width then
            (* Longer than a line: broken where it must be. *)
            let broken =
              List.concat_map
                (fun (style, text) ->
                  List.map
                    (fun text -> (style, text))
                    (split ~wide:(wide ~size style) ~width text))
                pieces
            in
            let top, x, placed, _gap =
              List.fold_left
                (fun (top, x, placed, gap) (style, text) ->
                  let w = wide ~size style text in
                  if x > 0. && x +. w > width then (
                    commit ~top ~filled:x placed;
                    (top +. line, w, [ (0., w, style, text, Joined) ], Joined))
                  else (top, x +. w, (x, w, style, text, gap) :: placed, Joined))
                (top, x, placed, gap) broken
            in
            next ~top ~x ~placed ~gap:Spaced rest
          else
            let x, placed, _gap =
              List.fold_left
                (fun (x, placed, gap) (style, text) ->
                  let w = wide ~size style text in
                  (x +. w, (x, w, style, text, gap) :: placed, Joined))
                (start, placed, gap) pieces
            in
            next ~top ~x ~placed ~gap:Spaced rest
    in
    next ~top ~x:0. ~placed:[] ~gap parts
  in
  let code ~muted ~left ~width ~top text =
    let pad = em *. 0.7 in
    let size = em and line = Float.round (em *. 1.4) in
    let style =
      {
        Page.bold = false;
        italic = false;
        code = true;
        struck = false;
        underline = false;
        link = None;
      }
    in
    let lines =
      List.concat_map
        (fun text ->
          match
            split ~wide:(wide ~size style) ~width:(width -. (2. *. pad)) text
          with
          | [] -> [ (Lined, "") ]
          | first :: rest ->
              (Lined, first) :: List.map (fun text -> (Joined, text)) rest)
        (String.split_on_char '\n'
           (String.concat "    " (String.split_on_char '\t' text)))
    in
    let bottom =
      top +. (2. *. pad) +. (Float.of_int (List.length lines) *. line)
    in
    show (D.fill faint (D.rounded (box left top (left +. width) bottom)));
    let last = List.length lines - 1 in
    List.iteri
      (fun i (gap, text) ->
        let over = top +. pad +. (Float.of_int i *. line) in
        (* Its first and last lines with the room around them. *)
        keep
          (if i = 0 then top else over)
          (if i = last then bottom else over +. line);
        words :=
          {
            left = left +. pad;
            width = wide ~size style text;
            top = over;
            line;
            size;
            text;
            style;
            muted;
            gap = (if i = 0 then Parted else gap);
          }
          :: !words)
      lines;
    bottom
  in
  let rec block ~muted ~left ~width ~top (b : Page.block) =
    match b with
    | Heading (level, inlines) ->
        (match String.trim (Page.text inlines) with
        | "" -> ()
        | title -> headings := { level; title; top } :: !headings);
        let size =
          em *. if level = 1 then title else if level = 2 then section else 1.
        in
        flow ~muted ~size ~left ~width ~top (parts ~bold:true inlines)
    | Paragraph inlines ->
        flow ~muted ~size:em ~left ~width ~top (parts ~bold:false inlines)
    | Code text -> code ~muted ~left ~width ~top text
    | Quote inside ->
        let into = em *. 1.1 in
        let bottom =
          blocks ~muted:true ~left:(left +. into) ~width:(width -. into) ~top
            inside
        in
        show
          (D.fill hairline
             (D.rounded (box left top (left +. (em *. 0.2)) bottom)));
        bottom
    | List items ->
        let into = em *. 1.7 in
        let line = Float.round (em *. leading) in
        List.fold_left
          (fun (top, gap) (item : Page.item) ->
            let top = top +. gap in
            let middle = top +. (line /. 2.) in
            (match item.mark with
            | Bullet ->
                show
                  (D.fill
                     (if muted then muted_color else Document_text)
                     (D.circle
                        { x = left +. (em *. 0.6); y = middle }
                        ~radius:(em *. 0.18)))
            | Number n ->
                show
                  (D.text ~align:Right
                     (if muted then muted_color else Document_text)
                     ~size:em
                     { x = left +. into -. (em *. 0.5); y = middle }
                     (Int.to_string n ^ "."))
            | Task { ticked; at } ->
                let half = Float.round (em *. 0.55) in
                let center = left +. half in
                let frame =
                  box (center -. half) (middle -. half) (center +. half)
                    (middle +. half)
                in
                show
                  (D.stroke muted_color ~width:1.
                     (D.rounded ~radius:(em *. 0.15) frame));
                if ticked then
                  show
                    (D.stroke Highlight ~width:(em *. 0.17)
                       [
                         Move_to { x = center -. (half *. 0.5); y = middle };
                         Line_to
                           {
                             x = center -. (half *. 0.1);
                             y = middle +. (half *. 0.45);
                           };
                         Line_to
                           {
                             x = center +. (half *. 0.6);
                             y = middle -. (half *. 0.45);
                           };
                       ]);
                show (D.area frame { word = None; act = Some (Tick at) }));
            let bottom =
              blocks ~in_item:true ~muted ~left:(left +. into)
                ~width:(width -. into) ~top item.blocks
            in
            (* An item with nothing in it is a line all the same. *)
            (Float.max bottom (top +. line), em *. 0.2))
          (top, 0.) items
        |> fst
    | Table { aligns; heads; rows } ->
        table ~muted ~left ~width ~top ~aligns ~heads rows
    | Rule ->
        let middle = Float.round (top +. (em /. 2.)) in
        show
          (D.fill hairline
             (D.rounded (box left middle (left +. width) (middle +. 1.))));
        keep top (top +. em);
        top +. em
  and blocks ?(in_item = false) ~muted ~left ~width ~top all =
    List.fold_left
      (fun (top, first, heading) (b : Page.block) ->
        let over =
          match b with
          | _ when first -> 0.
          | List _ when in_item -> em *. 0.2
          | Heading _ -> em *. (between +. 0.5)
          | Paragraph _ | Code _ | Quote _ | List _ | Table _ | Rule ->
              em *. between
        in
        let top = Float.round (top +. over) in
        (* A heading stays with the first line of what it is over. *)
        Option.iter (fun over -> keep over (top +. (em *. 2.5))) heading;
        let heading =
          match b with
          | Heading _ -> Some top
          | Paragraph _ | Code _ | Quote _ | List _ | Table _ | Rule -> None
        in
        (block ~muted ~left ~width ~top b, false, heading))
      (top, true, None) all
    |> fun (bottom, _first, _heading) -> bottom
  and table ~muted ~left ~width ~top ~aligns ~heads rows =
    let apart = em *. 1.2 and pad = em *. 0.35 in
    let count = List.length aligns in
    let head = List.map (parts ~bold:true) heads in
    let body = List.map (List.map (parts ~bold:false)) rows in
    let part_width = function
      | Unit pieces -> unit_width ~size:em pieces
      | New_line -> 0.
      | Shown _ -> em *. 8.
    in
    let columns =
      List.mapi
        (fun i align ->
          let cells =
            List.filter_map (fun row -> List.nth_opt row i) (head :: body)
          in
          let most f =
            List.fold_left
              (fun widest cell -> Float.max widest (f cell))
              0. cells
          in
          let least =
            most
              (List.fold_left (fun w part -> Float.max w (part_width part)) 0.)
          in
          let whole =
            most (fun cell ->
                List.fold_left
                  (fun w part -> w +. part_width part +. space em)
                  0. cell)
          in
          (align, least, whole))
        aligns
    in
    let room = width -. (apart *. Float.of_int (Int.max 0 (count - 1))) in
    let total =
      List.fold_left (fun sum (_, _, whole) -> sum +. whole) 0. columns
    in
    let leasts =
      List.fold_left
        (fun sum (_, least, _) ->
          sum +. Float.min least (room /. Float.of_int (Int.max 1 count)))
        0. columns
    in
    (* Each has its least, up to an even share, and of what is left as much as
       it wants beside the others. *)
    let sized =
      List.map
        (fun (align, least, whole) ->
          let least =
            Float.min least (room /. Float.of_int (Int.max 1 count))
          in
          let wants = whole -. least in
          let all = total -. leasts in
          ( align,
            least +. if all > 0. then (room -. leasts) *. wants /. all else 0.
          ))
        columns
    in
    let row ~line top cells =
      let _, bottom =
        List.fold_left
          (fun (x, bottom) ((align, w), cell) ->
            let ends =
              flow ~align ~muted ~gap:Lined ~size:em ~left:x ~width:w
                ~top:(top +. pad) cell
            in
            (x +. w +. apart, Float.max bottom ends))
          (left, top +. pad +. Float.round (em *. leading))
          (List.mapi
             (fun i column ->
               (column, Option.value (List.nth_opt cells i) ~default:[]))
             sized)
      in
      let bottom = bottom +. pad in
      show
        (D.fill line
           (D.rounded (box left bottom (left +. width) (bottom +. 1.))));
      keep top (bottom +. 1.);
      bottom +. 1.
    in
    let top =
      if List.is_empty head then top else row ~line:muted_color top head
    in
    List.fold_left (row ~line:hairline) top body
  in
  let room = Float.max em (width -. (2. *. margin *. em)) in
  let across = Float.min room (column *. em) in
  let left = Float.round ((width -. across) /. 2.) in
  let bottom =
    blocks ~muted:false ~left ~width:across ~top:(margin *. em) page
  in
  {
    words = Array.of_list (List.rev !words);
    under = List.rev !under;
    height = bottom +. (margin *. em);
    kept = List.sort (fun (a, _) (b, _) -> Float.compare a b) (List.rev !kept);
    headings = List.rev !headings;
  }

let pages ~height t =
  (* Taller than a page, it is parted. *)
  let kept =
    List.filter (fun (top, bottom) -> bottom -. top <= height) t.kept
  in
  let ends = List.fold_left (fun ends (_, b) -> Float.max ends b) 0. kept in
  let rec next from kept found =
    let rec up cut =
      match
        List.find_opt
          (fun (top, bottom) -> top > from && top < cut && cut < bottom)
          kept
      with
      | Some (top, _) -> up top
      | None -> cut
    in
    let upto = up (from +. height) in
    let found = (from, upto) :: found in
    if upto >= ends then List.rev found
    else
      match List.filter (fun (top, _) -> top >= upto) kept with
      | [] -> List.rev found
      | (top, _) :: _ as rest -> next top rest found
  in
  match kept with [] -> [ (0., height) ] | (top, _) :: _ -> next top kept []

let draw t ~(seen : D.rect) ~selected =
  let is_selected i =
    match selected with
    | Some (first, last) -> first <= i && i <= last
    | None -> false
  in
  (* As far as the next word on its line, so none of a line is between areas. *)
  let reach i w =
    let ends = w.left +. w.width in
    if i + 1 >= Array.length t.words then ends
    else
      let next = t.words.(i + 1) in
      if Float.equal next.top w.top && next.left >= ends then next.left
      else ends
  in
  let seen =
    List.filter
      (fun (_i, w) -> w.top <= seen.bottom && w.top +. w.line >= seen.top)
      (List.mapi (fun i w -> (i, w)) (Array.to_list t.words))
  in
  let rect w right : D.rect =
    { left = w.left; top = w.top; right; bottom = w.top +. w.line }
  in
  let middle w = w.top +. (w.line /. 2.) in
  let mark (i, w) =
    if not (is_selected i) then []
    else
      let right =
        if is_selected (i + 1) then reach i w else w.left +. w.width
      in
      [ D.fill selection (D.rounded (rect w right)) ]
  in
  let area (i, w) =
    D.area
      (rect w (reach i w))
      { word = Some i; act = Option.map (fun link -> Follow link) w.style.link }
  in
  (* Words alike on a line are drawn as one text, evenly spaced, and a link's
     line runs under all of it. *)
  let run (w, text, right) =
    let color : D.color =
      if Option.is_some w.style.link then Link
      else if w.muted then muted_color
      else Document_text
    in
    let rule y : target D.t =
      D.fill color
        (D.rounded { left = w.left; top = y; right; bottom = y +. 1. })
    in
    let base = middle w +. (w.size *. 0.357) in
    D.text ~bold:w.style.bold ~face:(face w.style) color ~size:w.size
      { x = w.left; y = middle w }
      text
    :: ((if Option.is_some w.style.link || w.style.underline then
           [ rule (Float.round (base +. (w.size *. 0.12))) ]
         else [])
       @ if w.style.struck then [ rule (Float.round (middle w)) ] else [])
  in
  let runs =
    List.fold_left
      (fun runs (_i, w) ->
        let right = w.left +. w.width in
        match (runs, w.gap) with
        | (first, text, _right) :: rest, (Joined | Spaced)
          when Float.equal first.top w.top
               && Float.equal first.size w.size
               && same_style first.style w.style ->
            let between =
              match w.gap with Spaced -> " " | Joined | Lined | Parted -> ""
            in
            (first, text ^ between ^ w.text, right) :: rest
        | _, (Joined | Spaced | Lined | Parted) -> (w, w.text, right) :: runs)
      [] seen
  in
  t.under @ List.concat_map mark seen
  @ List.concat_map run (List.rev runs)
  @ List.map area seen

let text t (first, last) =
  let b = Buffer.create 256 in
  Array.iteri
    (fun i w ->
      if first <= i && i <= last then (
        if i > first then
          Buffer.add_string b
            (match w.gap with
            | Joined -> ""
            | Spaced -> " "
            | Lined -> "\n"
            | Parted -> "\n\n");
        Buffer.add_string b w.text))
    t.words;
  Buffer.contents b

let all t =
  match Array.length t.words with 0 -> None | count -> Some (0, count - 1)
