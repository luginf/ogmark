module D = Guitype.Drawing

type words = {
  text : string;
  face : D.face;
  bold : bool;
  size : float;
  color : int;
  at : D.point;
}

type t =
  | Code of string
  | Words of words
  | Show of { file : string; frame : D.rect }
  | Link of string * D.rect

type paper = { width : float; height : float; margin : float }

let room paper = paper.height -. (2. *. paper.margin)
let height_of paper ~from y = paper.height -. paper.margin -. (y -. from)
let ink = 0x1a4db3

let mixed a b part =
  let channel shift =
    let of_ color = Float.of_int ((color lsr shift) land 0xff) in
    Float.to_int (Float.round (of_ a +. ((of_ b -. of_ a) *. part))) lsl shift
  in
  channel 16 lor channel 8 lor channel 0

let rec packed : D.color -> int = function
  | Panel | Document | Selected -> 0xffffff
  | Panel_text | Document_text | Selected_text -> 0x000000
  | Link | Highlight -> ink
  | Rgb color -> Guitype.Color.packed color
  | Mixed (a, b, part) -> mixed (packed a) (packed b) part
  | Faded (color, part) -> mixed 0xffffff (packed color) part
  | Contrast color ->
      let color = packed color in
      let light =
        (2 * ((color lsr 16) land 0xff))
        + (5 * ((color lsr 8) land 0xff))
        + (color land 0xff)
      in
      if light > 4 * 0xff then 0x000000 else 0xffffff

(* From and upto which heights an outline is. *)
let extent (path : D.path) =
  List.fold_left
    (fun extent (step : D.step) ->
      let points =
        match step with
        | Move_to p | Line_to p -> [ p ]
        | Curve_to (a, b, c) -> [ a; b; c ]
        | Close -> []
      in
      List.fold_left
        (fun (low, high) ({ y; _ } : D.point) ->
          (Float.min low y, Float.max high y))
        extent points)
    (Float.infinity, Float.neg_infinity)
    path

(* A capital's height is 0.714 of its font's, and a text is at its middle. *)
let baseline y size = y +. (size *. 0.357)

let of_drawing paper ~from ~upto ~measure ~number drawing =
  let turned = height_of paper ~from in
  let is_on (low, high) = low < upto && high > from in
  let rgb color =
    let part shift = Float.of_int ((color lsr shift) land 0xff) /. 255. in
    Printf.sprintf "%.3f %.3f %.3f" (part 16) (part 8) (part 0)
  in
  let outline path =
    let point ({ x; y } : D.point) = Printf.sprintf "%.2f %.2f" x (turned y) in
    String.concat " "
      (List.map
         (fun (step : D.step) ->
           match step with
           | Move_to p -> point p ^ " m"
           | Line_to p -> point p ^ " l"
           | Curve_to (a, b, c) ->
               Printf.sprintf "%s %s %s c" (point a) (point b) (point c)
           | Close -> "h")
         path)
  in
  (* A shape over the page's end shows as far as that alone. *)
  let within code =
    Printf.sprintf "q 0 %.2f %.2f %.2f re W n %s Q\n" (turned upto) paper.width
      (upto -. from) code
  in
  let shape : D.shape -> t option = function
    | Fill (color, path) when is_on (extent path) ->
        Some
          (Code
             (within
                (Printf.sprintf "%s rg %s f"
                   (rgb (packed color))
                   (outline path))))
    | Stroke (color, width, _ends, path) when is_on (extent path) ->
        Some
          (Code
             (within
                (Printf.sprintf "%s RG %.2f w %s S"
                   (rgb (packed color))
                   width (outline path))))
    | Text
        {
          text;
          at;
          align;
          color;
          size;
          bold;
          face;
          within = _;
          cut = _;
          angle = _;
        }
      when is_on (at.y, at.y) ->
        let width = measure ~bold ~face ~size text in
        let left =
          match align with
          | Left -> at.x
          | Center -> at.x -. (width /. 2.)
          | Right -> at.x -. width
        in
        let at : D.point = { x = left; y = turned (baseline at.y size) } in
        Some (Words { text; face; bold; size; color = packed color; at })
    | Image ({ file; _ }, _part, { left; top; right; bottom })
      when is_on (top, bottom) ->
        let frame : D.rect =
          { left; right; top = turned top; bottom = turned bottom }
        in
        Some (Show { file; frame })
    | Fill _ | Stroke _ | Text _ | Image _
    (* Nothing a page of words has. *)
    | Field _ | Button _ | Tab_row _ | Icon _ | Gradient _ | Pixels _ ->
        None
  in
  let foot number =
    let text = Int.to_string number and size = 9. in
    let width = measure ~bold:false ~face:D.Regular ~size text in
    Words
      {
        text;
        face = Regular;
        bold = false;
        size;
        color = 0x808080;
        at = { x = (paper.width -. width) /. 2.; y = paper.margin /. 2. };
      }
  in
  List.filter_map
    (function
      | D.Shape drawn -> shape drawn
      | Area ({ left; top; right; bottom }, address) ->
          Some
            (Link
               ( address,
                 { left; right; top = turned top; bottom = turned bottom } )))
    drawing
  @ Option.to_list (Option.map foot number)
