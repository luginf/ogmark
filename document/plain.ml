(* Its page is the text itself, in the fixed font, which keeps its spaces. *)
let page text : Page.block list =
  let size = String.length text in
  let size = if String.ends_with ~suffix:"\n" text then size - 1 else size in
  if size = 0 then [] else [ Code (String.sub text 0 size) ]

let spans text = Source.runs (Array.make (String.length text) Source.plain)

let line text at ends : Syntax.line =
  let indent = Scan.past text Scan.is_blank at ends - at in
  { indent; kind = Text; content = at + indent; close = ends; closed = ends }

let syntax : Syntax.t =
  {
    name = "Plain text";
    extensions = [ ".txt" ];
    mime = "text/plain";
    page;
    spans;
    marked = (fun _ _ ~from:_ ~upto:_ -> None);
    task_at = (fun _ _ -> Error ());
    delimiter = (fun _ -> None);
    line;
    prefix = (fun _ _ -> ("", ""));
    next_marker = (fun _ _ -> None);
    list_end = "";
    offers = (fun _ -> false);
    link = None;
    image = None;
    table = None;
  }
