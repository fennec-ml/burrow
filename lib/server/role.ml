type t = Read of string | Read_write of string | Root

let covers granted db = granted = "*" || granted = db

let allows ~write ~db = function
  | Root -> true
  | Read_write granted -> covers granted db
  | Read granted -> (not write) && covers granted db
