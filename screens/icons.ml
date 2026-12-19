(* The toolbar's pictures, each drawn on a grid of sixteen in the square it
   is given. *)

module D = Guitype.Drawing

let color : D.color = Panel_text

let grid (frame : D.rect) =
  let side = (frame.right -. frame.left) /. 16. in
  ( (fun x y : D.point ->
      { x = frame.left +. (x *. side); y = frame.top +. (y *. side) }),
    side )

let line frame points =
  let at, side = grid frame in
  let steps =
    List.mapi
      (fun i (x, y) : D.step ->
        if i = 0 then Move_to (at x y) else Line_to (at x y))
      points
  in
  D.stroke color ~width:(Float.max 1. (side *. 1.4)) steps

let box frame (left, top, right, bottom) : D.rect =
  let at, _side = grid frame in
  let first = at left top and last = at right bottom in
  { left = first.x; top = first.y; right = last.x; bottom = last.y }

let bar frame rect = D.fill color (D.rounded (box frame rect))

let letter ?(bold = false) ?(face = D.Regular) ?(size = 14.) ?(x = 8.) ?(y = 8.)
    text frame =
  let at, side = grid frame in
  D.text ~align:Center ~bold ~face color ~size:(side *. size) (at x y) text

let pencil frame =
  let at, side = grid frame in
  let width = Float.max 1. (side *. 1.2) in
  [
    D.stroke color ~width
      (D.polygon [ at 2. 14.; at 3. 10.2; at 11.2 2.; at 14. 4.8; at 5.8 13. ]);
    line frame [ (9.2, 4.); (12., 6.8) ];
  ]

let page frame =
  let side = snd (grid frame) in
  D.stroke color ~width:(Float.max 1. side)
    (D.rounded ~radius:side (box frame (2.5, 1.5, 13.5, 14.5)))
  :: List.map (bar frame)
       [ (5., 4.6, 11., 5.8); (5., 7.5, 11., 8.7); (5., 10.4, 9., 11.6) ]

let bold frame = [ letter ~bold:true "B" frame ]
let italic frame = [ letter ~face:Italic "I" frame ]
let struck frame = [ letter "S" frame; bar frame (2.5, 7.6, 13.5, 8.8) ]

let code frame =
  [
    line frame [ (5.5, 4.); (1.5, 8.); (5.5, 12.) ];
    line frame [ (10.5, 4.); (14.5, 8.); (10.5, 12.) ];
  ]

let lines_of frame rows =
  List.map (fun y -> bar frame (6., y -. 0.65, 15., y +. 0.65)) rows

let rows = [ 3.; 8.; 13. ]

let bullets frame =
  let at, side = grid frame in
  List.map
    (fun y -> D.fill color (D.circle (at 2.3 y) ~radius:(side *. 1.3)))
    rows
  @ lines_of frame rows

let numbers frame =
  List.mapi
    (fun i y ->
      letter ~bold:true ~size:6.5 ~x:2.3 ~y (Int.to_string (i + 1)) frame)
    rows
  @ lines_of frame rows

let tasks frame =
  let at, side = grid frame in
  [
    D.stroke color ~width:(Float.max 1. side)
      (D.rounded ~radius:(side *. 1.5) (box frame (1.5, 2., 13., 13.5)));
    D.stroke color ~width:(side *. 1.8)
      [ Move_to (at 4.5 7.5); Line_to (at 7. 10.2); Line_to (at 14.5 2.) ];
  ]

let quote frame = bar frame (1.5, 2.3, 3.3, 13.7) :: lines_of frame rows

let link frame =
  let _at, side = grid frame in
  let half (x0, x1) =
    let rect = box frame (x0, 5., x1, 11.) in
    D.stroke color
      ~width:(Float.max 1. (side *. 1.4))
      (D.rounded ~radius:(side *. 3.) rect)
  in
  [ half (0.8, 8.4); half (7.6, 15.2) ]

let image frame =
  let at, side = grid frame in
  [
    D.stroke color ~width:(Float.max 1. side)
      (D.rounded ~radius:side (box frame (1.5, 2.5, 14.5, 13.5)));
    D.fill color (D.circle (at 5. 6.) ~radius:(side *. 1.3));
    D.fill color
      (D.polygon [ at 3. 12.; at 7. 8.; at 9. 10.; at 11. 7.5; at 13. 12. ]);
  ]

let table frame =
  let _at, side = grid frame in
  D.stroke color ~width:(Float.max 1. side)
    (D.rounded ~radius:side (box frame (1.5, 2.5, 14.5, 13.5)))
  :: List.map (bar frame)
       [ (1.5, 5.5, 14.5, 6.5); (1.5, 9.3, 14.5, 10.1); (7.6, 2.5, 8.4, 13.5) ]
