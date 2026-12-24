(* What reading a text line by line takes, whatever its syntax. *)

type line = { from : int; upto : int }

type reading = {
  text : string;
  looks : Source.look array;
  mutable marks : (Source.mark * int * int) list;
  mutable numbers : int list;  (** Of the numbered titles, by level from 1. *)
}

let is_blank c = Char.equal c ' ' || Char.equal c '\t'
let is_space c = is_blank c || Char.equal c '\n'
let sub r from upto = String.sub r.text from (upto - from)

let paint r from upto f =
  for i = Int.max 0 from to Int.min (Array.length r.looks) upto - 1 do
    r.looks.(i) <- f r.looks.(i)
  done

let mute r from upto =
  paint r from upto (fun look ->
      { look with muted = true; bold = false; link = false })

let rec past text is i upto =
  if i < upto && is text.[i] then past text is (i + 1) upto else i

(* Where [from] up to [upto] ends without its trailing blanks. *)
let rec trimmed text from upto =
  if upto > from && is_blank text.[upto - 1] then trimmed text from (upto - 1)
  else upto

let has text at upto part =
  let n = String.length part in
  at >= 0
  && at + n <= upto
  &&
  let rec same i = i >= n || (text.[at + i] = part.[i] && same (i + 1)) in
  same 0

let is_blank_line r { from; upto } = past r.text is_blank from upto = upto

let email_login c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '-' -> true
  | _ -> false

let address_char c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '\x80' .. '\xff' -> true
  | c -> String.contains "%._/~:,=$@&+-?#" c

let is_image name =
  List.mem
    (String.lowercase_ascii (Filename.extension name))
    [ ".png"; ".jpg"; ".jpeg"; ".gif"; ".eps"; ".bmp"; ".svg" ]
  && String.for_all address_char name

let web_prefixes =
  [ "http://"; "https://"; "ftp://"; "news://"; "telnet://"; "gopher://" ]

(* An address written bare at [at]: where it ends, and what it opens. *)
let bare_address text from at upto =
  let boundary =
    at = from || not (email_login text.[at - 1] || text.[at - 1] = '@')
  in
  if not boundary then None
  else
    let lower =
      String.lowercase_ascii (String.sub text at (Int.min 9 (upto - at)))
    in
    let starting prefix = String.starts_with ~prefix lower in
    (* Past a [?], a form's signs are of the address too. *)
    let rec ends ?(form = false) i =
      if i >= upto then i
      else
        let c = text.[i] in
        if address_char c || (form && (c = ';' || c = '*')) then
          ends ~form:(form || c = '?') (i + 1)
        else i
    in
    let cut i =
      let rec back i =
        if i > at && String.contains ".,;:!?" text.[i - 1] then back (i - 1)
        else i
      in
      back i
    in
    let found upto' prefix =
      Some (upto', prefix ^ String.sub text at (upto' - at))
    in
    match List.find_opt starting web_prefixes with
    | Some prefix ->
        let last = cut (ends at) in
        if last > at + String.length prefix then found last "" else None
    | None ->
        if starting "www." || starting "ftp." then
          let last = cut (ends at) in
          if last > at + 4 then
            found last (if starting "ftp." then "ftp://" else "http://")
          else None
        else
          let rec login i =
            if i < upto && email_login text.[i] then login (i + 1) else i
          in
          let sign = login at in
          if sign = at || sign >= upto || text.[sign] <> '@' then None
          else
            let last = cut (login (sign + 1)) in
            let domain = String.sub text (sign + 1) (last - sign - 1) in
            (* It may be followed by a form, as [?subject=a]. *)
            let formed =
              if last < upto && text.[last] = '?' then cut (ends last) else last
            in
            if String.contains domain '.' then found formed "mailto:" else None

let lines_of text =
  let size = String.length text in
  let rec next at found =
    match String.index_from_opt text at '\n' with
    | Some ends -> next (ends + 1) ({ from = at; upto = ends } :: found)
    | None -> List.rev ({ from = at; upto = size } :: found)
  in
  next 0 []

let reading text =
  {
    text;
    looks = Array.make (String.length text) Source.plain;
    marks = [];
    numbers = [];
  }
