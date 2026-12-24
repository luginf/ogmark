let builtin = [ Markdown.syntax; Txt2tags.syntax; Plain.syntax ]
let default = Markdown.syntax
let examples = Examples.all

let of_path all path =
  let extension = String.lowercase_ascii (Filename.extension path) in
  List.find_opt (fun (s : Syntax.t) -> List.mem extension s.extensions) all

let named all name =
  List.find_opt (fun (s : Syntax.t) -> String.equal s.name name) all

let of_file all ~type_ path =
  if String.starts_with ~prefix:"text/" (String.lowercase_ascii type_) then
    of_path all path
  else None

let load folder =
  let files =
    match Sys.readdir folder with
    | names ->
        List.sort String.compare
          (List.filter
             (fun name -> Filename.check_suffix name ".syntax")
             (Array.to_list names))
    | exception Sys_error _ -> []
  in
  let all, wrong =
    List.fold_left
      (fun (all, wrong) file ->
        let refused why = (all, (file ^ ": " ^ why) :: wrong) in
        match
          In_channel.with_open_bin
            (Filename.concat folder file)
            In_channel.input_all
        with
        | exception Sys_error why -> refused why
        | text -> (
            match Described.of_string text with
            | Error why -> refused why
            | Ok syntax when Option.is_some (named all syntax.name) ->
                refused ("there is a syntax named " ^ syntax.name ^ " already")
            | Ok syntax -> (all @ [ syntax ], wrong)))
      (builtin, []) files
  in
  (all, List.rev wrong)
