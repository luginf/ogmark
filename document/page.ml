module Block = Cmarkit.Block
module Inline = Cmarkit.Inline

type style = {
  bold : bool;
  italic : bool;
  code : bool;
  struck : bool;
  underline : bool;
  link : string option;
}

type inline =
  | Words of style * string
  | Break
  | Picture of { file : string; description : string }

type mark = Bullet | Number of int | Task of { ticked : bool; at : int }
type align = Left | Center | Right

type block =
  | Heading of int * inline list
  | Paragraph of inline list
  | Code of string
  | Quote of block list
  | List of item list
  | Table of {
      aligns : align list;
      heads : inline list list;
      rows : inline list list list;
    }
  | Rule

and item = { mark : mark; blocks : block list }

let plain =
  {
    bold = false;
    italic = false;
    code = false;
    struck = false;
    underline = false;
    link = None;
  }

let plain_text inline =
  String.concat " "
    (List.map (String.concat "")
       (Inline.to_plain_text ~break_on_soft:false inline))

let destination defs link =
  match Inline.Link.reference_definition defs link with
  | Some (Cmarkit.Link_definition.Def (definition, _)) ->
      Option.map fst (Cmarkit.Link_definition.dest definition)
  | Some _ | None -> None

let rec inlines defs style (i : Inline.t) =
  let into style = inlines defs style in
  match i with
  | Inline.Inlines (all, _) -> List.concat_map (into style) all
  | Inline.Text (text, _) -> [ Words (style, text) ]
  | Inline.Strong_emphasis (e, _) ->
      into { style with bold = true } (Inline.Emphasis.inline e)
  | Inline.Emphasis (e, _) ->
      into { style with italic = true } (Inline.Emphasis.inline e)
  | Inline.Ext_strikethrough (s, _) ->
      into { style with struck = true } (Inline.Strikethrough.inline s)
  | Inline.Code_span (code, _) ->
      [ Words ({ style with code = true }, Inline.Code_span.code code) ]
  | Inline.Ext_math_span (math, _) ->
      [ Words ({ style with code = true }, Inline.Math_span.tex math) ]
  | Inline.Autolink (link, _) ->
      let shown = fst (Inline.Autolink.link link) in
      let address =
        if Inline.Autolink.is_email link then "mailto:" ^ shown else shown
      in
      [ Words ({ style with link = Some address }, shown) ]
  | Inline.Link (link, _) ->
      into { style with link = destination defs link } (Inline.Link.text link)
  | Inline.Image (image, _) ->
      let description = plain_text (Inline.Link.text image) in
      [
        (match destination defs image with
        | Some file -> Picture { file; description }
        | None -> Words (style, description));
      ]
  | Inline.Break (break, _) -> (
      match Inline.Break.type' break with
      | `Hard -> [ Break ]
      | `Soft -> [ Words (style, " ") ])
  (* HTML is not shown, but for the one tag Markdown has no way to say. *)
  | Inline.Raw_html (lines, _) ->
      let tag =
        String.concat "" (List.map Cmarkit.Block_line.tight_to_string lines)
      in
      if String.starts_with ~prefix:"<br" (String.lowercase_ascii tag) then
        [ Break ]
      else []
  | _ -> []

let lines_text lines =
  String.concat "\n" (List.map Cmarkit.Block_line.to_string lines)

(* Where [part] first is in [text], from [at] on. *)
let rec found text part at =
  if at + String.length part > String.length text then None
  else if String.equal (String.sub text at (String.length part)) part then
    Some at
  else found text part (at + 1)

(* The text without its comments; one never closed stays, as it would hide all
   that follows. *)
let rec uncommented text =
  match found text "<!--" 0 with
  | None -> text
  | Some opening -> (
      match found text "-->" (opening + 4) with
      | None -> text
      | Some closing ->
          let after = closing + 3 in
          String.sub text 0 opening
          ^ uncommented (String.sub text after (String.length text - after)))

let rec blocks defs (b : Block.t) =
  match b with
  | Block.Blocks (all, _) -> List.concat_map (blocks defs) all
  | Block.Heading (heading, _) ->
      [
        Heading
          ( Block.Heading.level heading,
            inlines defs plain (Block.Heading.inline heading) );
      ]
  | Block.Paragraph (paragraph, _) ->
      [ Paragraph (inlines defs plain (Block.Paragraph.inline paragraph)) ]
  | Block.Code_block (code, _) | Block.Ext_math_block (code, _) ->
      [ Code (lines_text (Block.Code_block.code code)) ]
  | Block.Html_block (lines, _) ->
      let shown = String.trim (uncommented (lines_text lines)) in
      if String.equal shown "" then [] else [ Code shown ]
  | Block.Block_quote (quote, _) ->
      [ Quote (blocks defs (Block.Block_quote.block quote)) ]
  | Block.List (list, _) ->
      let kind = Block.List'.type' list in
      [
        List
          (List.mapi
             (fun place (item, _) ->
               let mark =
                 match (Block.List_item.ext_task_marker item, kind) with
                 | Some (mark, meta), _ ->
                     let ticked =
                       match
                         Block.List_item.task_status_of_task_marker mark
                       with
                       | `Checked -> true
                       | `Unchecked | `Cancelled | `Other _ -> false
                     in
                     (* Its place starts at its bracket. *)
                     Task
                       {
                         ticked;
                         at =
                           1
                           + Cmarkit.Textloc.first_byte
                               (Cmarkit.Meta.textloc meta);
                       }
                 | None, `Unordered _ -> Bullet
                 | None, `Ordered (first, _) -> Number (first + place)
               in
               { mark; blocks = blocks defs (Block.List_item.block item) })
             (Block.List'.items list));
      ]
  | Block.Ext_table (table, _) ->
      let columns = Block.Table.col_count table in
      (* A row may be short of cells. *)
      let padded empty cells =
        List.init columns (fun i ->
            Option.value (List.nth_opt cells i) ~default:empty)
      in
      let cells row =
        padded [] (List.map (fun (cell, _) -> inlines defs plain cell) row)
      in
      let rows = List.map (fun ((row, _), _) -> row) (Block.Table.rows table) in
      let aligns =
        Option.value ~default:[]
          (List.find_map
             (function
               | `Sep seps ->
                   Some
                     (List.map
                        (fun ((align, _), _) ->
                          match align with
                          | Some `Right -> Right
                          | Some `Center -> Center
                          | Some `Left | None -> Left)
                        seps)
               | `Header _ | `Data _ -> None)
             rows)
      in
      [
        Table
          {
            aligns = padded Left aligns;
            heads =
              Option.value ~default:[]
                (List.find_map
                   (function
                     | `Header row -> Some (cells row)
                     | `Sep _ | `Data _ -> None)
                   rows);
            rows =
              List.filter_map
                (function
                  | `Data row -> Some (cells row) | `Sep _ | `Header _ -> None)
                rows;
          };
      ]
  | Block.Thematic_break _ -> [ Rule ]
  | Block.Ext_footnote_definition (note, _) -> (
      let label =
        Words (plain, Cmarkit.Label.key (Block.Footnote.label note) ^ " ")
      in
      match blocks defs (Block.Footnote.block note) with
      | Paragraph words :: rest -> Paragraph (label :: words) :: rest
      | rest -> Paragraph [ label ] :: rest)
  | _ -> []

let of_string text =
  let doc = Cmarkit.Doc.of_string ~locs:true ~strict:false text in
  blocks (Cmarkit.Doc.defs doc) (Cmarkit.Doc.block doc)

let pictures page =
  let of_inline = function
    | Picture { file; _ } -> Some file
    | Words _ | Break -> None
  in
  let of_inlines = List.filter_map of_inline in
  let rec of_block = function
    | Heading (_, words) | Paragraph words -> of_inlines words
    | Quote inside -> List.concat_map of_block inside
    | List items ->
        List.concat_map (fun item -> List.concat_map of_block item.blocks) items
    | Table { heads; rows; aligns = _ } ->
        List.concat_map of_inlines (heads @ List.concat rows)
    | Code _ | Rule -> []
  in
  List.sort_uniq String.compare (List.concat_map of_block page)

let text inlines =
  String.concat ""
    (List.map
       (function
         | Words (_, text) -> text
         | Break -> " "
         | Picture { description; file = _ } -> description)
       inlines)

let words page =
  let is_space c = Char.equal c ' ' || Char.equal c '\n' || Char.equal c '\t' in
  let in_text text =
    fst
      (String.fold_left
         (fun (count, inside) c ->
           if is_space c then (count, false)
           else ((if inside then count else count + 1), true))
         (0, false) text)
  in
  let in_inlines words =
    in_text
      (String.concat ""
         (List.map
            (function
              | Words (_, text) -> text | Break -> " " | Picture _ -> " ")
            words))
  in
  let sum f all = List.fold_left (fun count one -> count + f one) 0 all in
  let rec in_block = function
    | Heading (_, words) | Paragraph words -> in_inlines words
    | Code text -> in_text text
    | Quote inside -> sum in_block inside
    | List items -> sum (fun item -> sum in_block item.blocks) items
    | Table { heads; rows; aligns = _ } ->
        sum in_inlines heads + sum (sum in_inlines) rows
    | Rule -> 0
  in
  sum in_block page
