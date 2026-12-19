type t = { text : string; returns : bool; marked : bool }

let empty = { text = ""; returns = false; marked = false }
let mark = "\xef\xbb\xbf"

let of_bytes bytes =
  if String.contains bytes '\000' || not (String.is_valid_utf_8 bytes) then
    Error `Not_text
  else
    let marked = String.starts_with ~prefix:mark bytes in
    let start = if marked then String.length mark else 0 in
    let text = String.sub bytes start (String.length bytes - start) in
    let lines = String.split_on_char '\n' text in
    let last = List.length lines - 1 in
    let returned line = String.ends_with ~suffix:"\r" line in
    (* Only where every line does, as no mix of the two could be kept. *)
    let returns =
      last > 0
      && List.for_all Fun.id
           (List.mapi (fun i line -> i = last || returned line) lines)
    in
    let bare i line =
      if returns && i < last then String.sub line 0 (String.length line - 1)
      else line
    in
    Ok { text = String.concat "\n" (List.mapi bare lines); returns; marked }

let to_bytes { text; returns; marked } =
  let text =
    if returns then String.concat "\r\n" (String.split_on_char '\n' text)
    else text
  in
  if marked then mark ^ text else text

let is_markdown ~type_ path =
  String.starts_with ~prefix:"text/" (String.lowercase_ascii type_)
  && List.mem
       (String.lowercase_ascii (Filename.extension path))
       [ ".md"; ".markdown" ]

(* On the disk when it returns: what a disk refuses, some only as a file is
   closed. *)
let put path bytes =
  let file =
    Unix.openfile path [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o644
  in
  let close () = Unix.close file in
  match
    let rec from at =
      if at < String.length bytes then
        from (at + Unix.write_substring file bytes at (String.length bytes - at))
    in
    from 0;
    Unix.fsync file
  with
  | () -> close ()
  | exception failed ->
      let trace = Printexc.get_raw_backtrace () in
      (match close () with () -> () | exception Unix.Unix_error _ -> ());
      Printexc.raise_with_backtrace failed trace

let write path bytes =
  let beside =
    Filename.concat (Filename.dirname path)
      ("." ^ Filename.basename path ^ ".saving")
  in
  let remove () =
    match Unix.unlink beside with () -> () | exception Unix.Unix_error _ -> ()
  in
  match
    (match put beside bytes with
    | () -> ()
    (* Nothing new may be put there, though the file may be written. *)
    | exception Unix.Unix_error ((EACCES | EPERM | EROFS), _, _) -> ());
    match put path bytes with
    | () -> remove ()
    | exception Unix.Unix_error (ENOSPC, _, _) ->
        (* Room for it once, if not for it twice. *)
        remove ();
        put path bytes
  with
  | () -> Ok ()
  | exception Unix.Unix_error (e, _, _) ->
      remove ();
      Error (`File (Unix.error_message e))
