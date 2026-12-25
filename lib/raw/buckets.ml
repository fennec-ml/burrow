open Query

type t = {
  control : string;
  count : string;
  columns : string;
  common : (string * string) option;
  maybe : Selector.test option;
  surely : Selector.test option;
  only : string list option;
}

let make ~control ~count ~columns ?common ?maybe ?surely ?only () = { control; count; columns; common; maybe; surely; only = Columns.names only }
