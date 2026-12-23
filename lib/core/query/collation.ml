open Refused

type case_first = Off | Lower | Upper
type alternate = Non_ignorable | Shifted
type max_variable = Punct | Space

type settings = {
  locale : string;
  case_level : bool;
  case_first : case_first;
  strength : int;
  numeric_ordering : bool;
  alternate : alternate;
  max_variable : max_variable;
  normalization : bool;
  backwards : bool;
}

type t = { settings : settings; key : string -> string; plain : string }
type language = { usual : settings; make : settings -> t }

let version = "57.1"
let languages = ref (fun _ -> refuse 72 "there are no collations here: call Burrow_system.install")

(* ---- as a document --------------------------------------------------------------- *)

let case_firsts = [ ("off", Off); ("lower", Lower); ("upper", Upper) ]
let alternates = [ ("non-ignorable", Non_ignorable); ("shifted", Shifted) ]
let max_variables = [ ("punct", Punct); ("space", Space) ]
let name_of names v = Bson.String (fst (List.find (fun (_, v') -> v' = v) names))

let to_bson t =
  let s = t.settings in
  Bson.Document
    [ ("locale", String s.locale); ("caseLevel", Bool s.case_level); ("caseFirst", name_of case_firsts s.case_first); ("strength", Int s.strength);
      ("numericOrdering", Bool s.numeric_ordering); ("alternate", name_of alternates s.alternate); ("maxVariable", name_of max_variables s.max_variable);
      ("normalization", Bool s.normalization); ("backwards", Bool s.backwards); ("version", String version) ]

let one_of names name value =
  match List.assoc_opt value names with Some v -> v | None -> refuse 2 "Enumeration value '%s' for field 'collation.%s' is not a valid value." value name

let strength v =
  match Num.clamp (Option.value (Num.to_long v) ~default:Int64.max_int) with
  | n when n < 0 -> refuse 2 "BSON field 'strength' value must be >= 0, actual value '%d'" n
  | n when n > 5 -> refuse 2 "BSON field 'strength' value must be <= 5, actual value '%d'" n
  | 0 -> refuse 2 "Enumeration value '0' for field 'collation.strength' is not a valid value."
  | n -> n

let check (name, (v : Bson.t)) =
  let expected what = refuse 14 "BSON field 'collation.%s' is the wrong type '%s', expected %s" name (Schema.type_name v) what in
  match (name, v) with
  | ("locale" | "version" | "caseFirst" | "alternate" | "maxVariable" | "caseLevel" | "numericOrdering" | "normalization" | "backwards" | "strength"), Null -> ()
  | "caseFirst", String s -> ignore (one_of case_firsts name s)
  | "alternate", String s -> ignore (one_of alternates name s)
  | "maxVariable", String s -> ignore (one_of max_variables name s)
  | ("locale" | "version" | "caseFirst" | "alternate" | "maxVariable"), _ -> ( match v with String _ -> () | _ -> expected "type 'string'")
  | ("caseLevel" | "numericOrdering" | "normalization" | "backwards"), _ -> ( match v with Bool _ -> () | _ -> expected "type 'bool'")
  | "strength", _ -> if Num.is_number v then ignore (strength v) else expected "types '[long, int, double, decimal]'"
  | _ -> refuse 40415 "BSON field 'collation.%s' is an unknown field." name

let of_bson spec =
  let given = match (spec : Bson.t) with Document given -> given | v -> refuse 14 "Expected field collation to be of type object, not %s" (Schema.type_name v) in
  List.iter check given;
  let text name = match List.assoc_opt name given with Some (Bson.String s) -> Some s | _ -> None in
  let flag name usual = match List.assoc_opt name given with Some (Bson.Bool b) -> b | _ -> usual in
  let one_of names name usual = Option.fold ~none:usual ~some:(one_of names name) (text name) in
  let invalid format = Printf.ksprintf (fun why -> refuse 2 "%s in: %s" why (Bson.to_string spec)) format in
  match text "locale" with
  | None -> refuse 40414 "BSON field 'collation.locale' is missing but a required field"
  | Some "simple" -> None
  | Some "" -> invalid "Field 'locale' cannot be the empty string"
  | Some locale -> (
    match !languages locale with
    | Error meant ->
      refuse 2 "Field 'locale' is invalid in: %s%s" (Bson.to_string spec) (match meant with Some name -> ". Did you mean '" ^ name ^ "'?" | None -> "")
    | Ok { usual; make } ->
      let s =
        { locale; case_level = flag "caseLevel" usual.case_level; case_first = one_of case_firsts "caseFirst" usual.case_first;
          strength = (match List.assoc_opt "strength" given with None | Some Null -> usual.strength | Some v -> strength v);
          numeric_ordering = flag "numericOrdering" usual.numeric_ordering; alternate = one_of alternates "alternate" usual.alternate;
          max_variable = one_of max_variables "maxVariable" usual.max_variable; normalization = flag "normalization" usual.normalization;
          backwards = flag "backwards" usual.backwards }
      in
      if s.backwards && s.strength = 1 then invalid "'backwards' is invalid with 'strength' of 1";
      if s.case_first <> Off && s.strength < 3 && not s.case_level then invalid "'caseFirst' is invalid unless 'caseLevel' is on or 'strength' is greater than 2";
      (match text "version" with
       | Some other when other <> version ->
         refuse 161 "Requested collation version %s but the only available collator version was %s. Requested collation spec: %s" other version (Bson.to_string spec)
       | _ -> ());
      Some (make s))

(* ---- in the place of a text ---------------------------------------------------------- *)

let rec has_text : Bson.t -> bool = function
  | String _ | Symbol _ -> true
  | Array l -> List.exists has_text l
  | Document fields -> List.exists (fun (_, v) -> has_text v) fields
  | _ -> false

let rec replaced ~symbols t (v : Bson.t) : Bson.t =
  match v with
  | String s -> String (t.key s)
  | Symbol s when symbols -> Symbol (t.key s)
  | Array (_ :: _ as l) -> Array (List.map (replaced ~symbols t) l)
  | Document fields -> Document (List.map (fun (name, v) -> (name, replaced ~symbols t v)) fields)
  | _ -> v

let value by v = match by with None -> v | Some t -> replaced ~symbols:true t v
let values by l = if Option.is_none by then l else List.map (value by) l
let entry by v = match by with None -> v | Some t -> replaced ~symbols:false t v
let compare = function None -> Bson.compare | by -> fun a b -> Bson.compare (value by a) (value by b)
let same a b = match (a, b) with None, None -> true | Some a, Some b -> a == b || a.settings = b.settings | _ -> false
