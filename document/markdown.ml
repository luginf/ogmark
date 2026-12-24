let is_blank c = Char.equal c ' ' || Char.equal c '\t'

let starts_with text at prefix =
  at + String.length prefix <= String.length text
  && String.equal (String.sub text at (String.length prefix)) prefix

let line text at ends : Syntax.line =
  let rec while_ is i =
    if i < ends && is text.[i] then while_ is (i + 1) else i
  in
  let indent = while_ is_blank at in
  let found kind content : Syntax.line =
    {
      indent = indent - at;
      kind;
      content = Int.min ends content;
      close = ends;
      closed = ends;
    }
  in
  let spaced i = i >= ends || Char.equal text.[i] ' ' in
  let signs = while_ (Char.equal '#') indent in
  let digits = while_ (function '0' .. '9' -> true | _ -> false) indent in
  let is_bullet =
    indent < ends && String.contains "-*+" text.[indent] && spaced (indent + 1)
  in
  let is_task =
    is_bullet
    && List.exists (starts_with text (indent + 2)) [ "[ ]"; "[x]"; "[X]" ]
    && spaced (indent + 5)
  in
  let is_number =
    digits > indent && digits < ends
    && String.contains ".)" text.[digits]
    && spaced (digits + 1)
  in
  if signs > indent && signs - indent <= 6 && spaced signs then
    found (Heading (signs - indent)) (signs + 1)
  else if is_task then found Tasks (indent + 6)
  else if is_bullet then found Bullets (indent + 2)
  else if is_number then found Numbers (digits + 2)
  else if indent < ends && Char.equal text.[indent] '>' then
    found Quote
      (if indent + 1 < ends && spaced (indent + 1) then indent + 2
       else indent + 1)
  else found Text indent

let prefix (kind : Syntax.paragraph) place =
  let before =
    match kind with
    | Text -> ""
    | Heading n -> String.make n '#' ^ " "
    | Bullets -> "- "
    | Numbers -> Int.to_string (place + 1) ^ ". "
    | Tasks -> "- [ ] "
    | Quote -> "> "
  in
  (before, "")

let next_marker (kind : Syntax.paragraph) marker =
  match kind with
  | Text | Heading _ -> None
  | Bullets | Quote -> Some marker
  | Tasks -> Some (String.sub marker 0 2 ^ "[ ] ")
  | Numbers ->
      let size = String.length marker in
      let digits = size - 2 in
      Option.map
        (fun n -> Int.to_string (n + 1) ^ String.sub marker digits 2)
        (int_of_string_opt (String.sub marker 0 digits))

let syntax : Syntax.t =
  {
    name = "Markdown";
    extensions = [ ".md"; ".markdown" ];
    mime = "text/markdown";
    page = Page.of_string;
    spans = Source.spans;
    marked =
      (fun text mark ~from ~upto ->
        Option.map
          (fun (span, n) -> (span, n, n))
          (Source.marked text mark ~from ~upto));
    task_at = Source.task_at;
    delimiter =
      (fun mark ->
        let both d = Some (d, d) in
        match mark with
        | Bold -> both "**"
        | Italic -> both "*"
        | Struck -> both "~~"
        | Code -> both "`");
    line;
    prefix;
    next_marker;
    list_end = "";
    offers = (fun _ -> true);
    link =
      Some
        (fun ~shown ~address ->
          (Printf.sprintf "[%s](%s)" shown address, 1, String.length shown + 3));
    image =
      Some
        (fun ~description ~file ->
          let address =
            if String.exists (fun c -> is_blank c || Char.equal c '\n') file
            then "<" ^ file ^ ">"
            else file
          in
          Printf.sprintf "![%s](%s)" description address);
    table =
      Some
        ( "| Heading | Heading |\n| ------- | ------- |\n| Cell    | Cell    |\n",
          2 );
  }
