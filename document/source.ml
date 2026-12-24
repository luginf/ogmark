module Block = Cmarkit.Block
module Inline = Cmarkit.Inline
module Textloc = Cmarkit.Textloc

type mark = Bold | Italic | Struck | Code
type size = Body | Section | Title

type look = {
  size : size;
  bold : bool;
  italic : bool;
  fixed : bool;
  muted : bool;
  link : bool;
}

type span = { from : int; upto : int; look : look }

let plain =
  {
    size = Body;
    bold = false;
    italic = false;
    fixed = false;
    muted = false;
    link = false;
  }

let same a b =
  Bool.equal a.bold b.bold
  && Bool.equal a.italic b.italic
  && Bool.equal a.fixed b.fixed && Bool.equal a.muted b.muted
  && Bool.equal a.link b.link
  &&
  match (a.size, b.size) with
  | Body, Body | Section, Section | Title, Title -> true
  | (Body | Section | Title), _ -> false

(* From the last byte back, a span a run of one look. *)
let runs looks =
  let rec next i found =
    if i < 0 then found
    else
      match found with
      | span :: rest when same span.look looks.(i) ->
          next (i - 1) ({ span with from = i } :: rest)
      | [] | _ :: _ ->
          next (i - 1) ({ from = i; upto = i + 1; look = looks.(i) } :: found)
  in
  next (Array.length looks - 1) []

let parse text =
  Cmarkit.Doc.of_string ~locs:true ~layout:true ~strict:false text

(* Where a node is, if it is anywhere. *)
let place meta =
  let loc = Cmarkit.Meta.textloc meta in
  if Textloc.is_none loc || Textloc.is_empty loc then None
  else Some (Textloc.first_byte loc, Textloc.last_byte loc + 1)

let is_blank c = Char.equal c ' ' || Char.equal c '\t'

(* The lines of the bytes from [from] up to [upto], each as where it starts
   and ends. *)
let lines text ~from ~upto =
  let rec next at found =
    if at >= upto then List.rev found
    else
      let ends =
        match String.index_from_opt text at '\n' with
        | Some i when i < upto -> i
        | Some _ | None -> upto
      in
      next (ends + 1) ((at, ends) :: found)
  in
  next from []

let spans text =
  let size = String.length text in
  let looks = Array.make size plain in
  let paint (from, upto) f =
    for i = Int.max 0 from to Int.min size upto - 1 do
      looks.(i) <- f looks.(i)
    done
  in
  let mute =
   fun look -> { look with muted = true; bold = false; link = false }
  in
  let at meta f = Option.iter f (place meta) in
  (* A run between delimiters [n] long. *)
  let between meta n f =
    at meta (fun (from, upto) ->
        paint (from, upto) f;
        paint (from, from + n) mute;
        paint (upto - n, upto) mute)
  in
  let inline folder () (i : Inline.t) =
    (match i with
    | Inline.Strong_emphasis (_, meta) ->
        between meta 2 (fun look -> { look with bold = true })
    | Inline.Emphasis (_, meta) ->
        between meta 1 (fun look -> { look with italic = true })
    | Inline.Ext_strikethrough (_, meta) -> between meta 2 Fun.id
    | Inline.Code_span (code, meta) ->
        between meta (Inline.Code_span.backtick_count code) (fun look ->
            { look with fixed = true })
    | Inline.Link (link, meta) ->
        at meta (fun place -> paint place mute);
        let words =
          Inline.meta ~ext:(fun _ -> Cmarkit.Meta.none) (Inline.Link.text link)
        in
        at words (fun place ->
            paint place (fun look -> { look with muted = false; link = true }))
    | Inline.Image (_, meta) | Inline.Raw_html (_, meta) ->
        at meta (fun place -> paint place mute)
    | Inline.Autolink (_, meta) ->
        at meta (fun place ->
            paint place (fun look -> { look with link = true }))
    | _ -> ());
    ignore (folder : unit Cmarkit.Folder.t);
    Cmarkit.Folder.default
  in
  (* A line's first bytes that are [is], muted. *)
  let mute_start is (from, upto) =
    let rec past i = if i < upto && is text.[i] then past (i + 1) else i in
    paint (from, past from) mute
  in
  let block folder () (b : Block.t) =
    ignore (folder : unit Cmarkit.Folder.t);
    (match b with
    | Block.Heading (heading, meta) ->
        let size = if Block.Heading.level heading = 1 then Title else Section in
        at meta (fun (from, upto) ->
            paint (from, upto) (fun look -> { look with size; bold = true });
            match Block.Heading.layout heading with
            | `Atx _ ->
                mute_start (fun c -> Char.equal c '#' || is_blank c) (from, upto)
            | `Setext _ -> (
                match List.rev (lines text ~from ~upto) with
                | underline :: _ ->
                    paint underline (fun look ->
                        { (mute look) with size = Body })
                | [] -> ()))
    | Block.Code_block (code, meta) ->
        at meta (fun place ->
            paint place (fun look -> { look with fixed = true });
            match Block.Code_block.layout code with
            | `Indented -> ()
            | `Fenced _ ->
                paint place mute;
                List.iter
                  (fun (_, meta) ->
                    at meta (fun place ->
                        paint place (fun look -> { look with muted = false })))
                  (Block.Code_block.code code))
    | Block.Block_quote (_, meta) ->
        at meta (fun (from, upto) ->
            (* Its place starts past its first sign. *)
            let rec back i =
              if i > 0 && (Char.equal text.[i - 1] '>' || is_blank text.[i - 1])
              then back (i - 1)
              else i
            in
            let from = back from in
            List.iter
              (mute_start (fun c -> Char.equal c '>' || is_blank c))
              (lines text ~from ~upto))
    | Block.List (list, _) ->
        List.iter
          (fun (item, _) ->
            at
              (snd (Block.List_item.marker item))
              (fun place -> paint place mute);
            Option.iter
              (fun (_, meta) -> at meta (fun place -> paint place mute))
              (Block.List_item.ext_task_marker item))
          (Block.List'.items list)
    | Block.Ext_table (_, meta) ->
        at meta (fun (from, upto) ->
            paint (from, upto) (fun look -> { look with fixed = true });
            List.iter
              (fun (from, upto) ->
                let rule =
                  String.for_all
                    (fun c -> String.contains "|-: \t" c)
                    (String.sub text from (upto - from))
                in
                for i = from to upto - 1 do
                  if rule || Char.equal text.[i] '|' then paint (i, i + 1) mute
                done)
              (lines text ~from ~upto))
    | Block.Thematic_break (_, meta)
    | Block.Html_block (_, meta)
    | Block.Link_reference_definition (_, meta) ->
        at meta (fun place -> paint place mute)
    | _ -> ());
    Cmarkit.Folder.default
  in
  let nothing _folder () _ = () in
  let folder =
    Cmarkit.Folder.make ~block ~inline ~block_ext_default:nothing
      ~inline_ext_default:nothing ()
  in
  Cmarkit.Folder.fold_doc folder () (parse text);
  runs looks

let marked text mark ~from ~upto =
  let innermost found meta n =
    match (place meta, found) with
    | Some (f, u), Some (span, _)
      when f <= from && upto <= u && u - f > span.upto - span.from ->
        found
    | Some (f, u), _ when f <= from && upto <= u ->
        Some ({ from = f; upto = u; look = plain }, n)
    | (Some _ | None), _ -> found
  in
  let inline folder found (i : Inline.t) =
    ignore (folder : (span * int) option Cmarkit.Folder.t);
    let into found =
      match i with
      | Inline.Strong_emphasis (e, _) | Inline.Emphasis (e, _) ->
          Cmarkit.Folder.fold_inline folder found (Inline.Emphasis.inline e)
      | Inline.Ext_strikethrough (s, _) ->
          Cmarkit.Folder.fold_inline folder found
            (Inline.Strikethrough.inline s)
      | _ -> found
    in
    let here =
      match (mark, i) with
      | Bold, Inline.Strong_emphasis (_, meta) -> Some (innermost found meta 2)
      | Italic, Inline.Emphasis (_, meta) -> Some (innermost found meta 1)
      | Struck, Inline.Ext_strikethrough (_, meta) ->
          Some (innermost found meta 2)
      | Code, Inline.Code_span (code, meta) ->
          Some (innermost found meta (Inline.Code_span.backtick_count code))
      | (Bold | Italic | Struck | Code), _ -> None
    in
    match here with
    | Some found -> Cmarkit.Folder.ret (into found)
    | None -> Cmarkit.Folder.default
  in
  let same _folder found _ = found in
  let folder =
    Cmarkit.Folder.make ~inline ~block_ext_default:same ~inline_ext_default:same
      ()
  in
  Cmarkit.Folder.fold_doc folder None (parse text)

let task_at text byte =
  let within = byte > 0 && byte + 1 < String.length text in
  if
    not
      (within
      && Char.equal text.[byte - 1] '['
      && Char.equal text.[byte + 1] ']')
  then Error ()
  else
    let mark = if Char.equal text.[byte] ' ' then 'x' else ' ' in
    Ok (String.mapi (fun i c -> if i = byte then mark else c) text)
