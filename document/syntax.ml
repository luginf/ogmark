type paragraph = Text | Heading of int | Bullets | Numbers | Tasks | Quote

type line = {
  indent : int;
  kind : paragraph;
  content : int;
  close : int;
  closed : int;
}

type t = {
  name : string;
  extensions : string list;
  mime : string;
  page : string -> Page.block list;
  spans : string -> Source.span list;
  marked :
    string ->
    Source.mark ->
    from:int ->
    upto:int ->
    (Source.span * int * int) option;
  task_at : string -> int -> (string, unit) result;
  delimiter : Source.mark -> (string * string) option;
  line : string -> int -> int -> line;
  prefix : paragraph -> int -> string * string;
  next_marker : paragraph -> string -> string option;
  list_end : string;
  offers : paragraph -> bool;
  link : (shown:string -> address:string -> string * int * int) option;
  image : (description:string -> file:string -> string) option;
  table : (string * int) option;
}
