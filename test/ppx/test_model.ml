open Burrow_sift

type status = Open | In_progress | ReviewNeeded [@label "Needs review"] | Closed [@name "done"] [@@deriving model]

module Priority = struct
  type t = Low | High [@@deriving model]
end

module Shelf = struct
  type zone = Front | Back_room [@name "back-room"] [@@deriving model]
end

type t = {
  id : string;
  title : string;
  tags : string list;
  note : string option;
  status : status;
  priority : Priority.t;
  history : status list;
  zone : Shelf.zone;
}
[@@deriving model]

let%test "a record of every kind of field goes there and back, as a document and as JSON" =
  let v =
    { id = "507f1f77bcf86cd799439011"; title = "hi"; tags = [ "a"; "b" ]; note = Some "n"; status = In_progress;
      priority = Priority.High; history = [ Open; ReviewNeeded; Closed ]; zone = Shelf.Back_room }
  in
  let has = Hunt_unit.contains in
    (match Sift.decode codec (Sift.to_bson codec v) with Ok v' -> Sift.equal codec v v' | _ -> false)
    && (match Sift.decode_json codec (Sift.encode_json codec v) with Ok v' -> Sift.equal codec v v' | _ -> false)
    && String.equal (Sift.field_name Fields.title) "title"
    && Sift.field_required Fields.id
    && not (Sift.field_required Fields.note)
    && (let j = Sift.encode_json codec v in
        has j {|"status":"in_progress"|} && has j {|"priority":"high"|} && has j {|"zone":"back-room"|}
        && has j {|"history":["open","review_needed","done"]|})
    && (match Sift.decode_json status_codec {|"done"|} with Ok Closed -> true | _ -> false)
    && (match Sift.decode_json codec {|{"_id":"507f1f77bcf86cd799439011","title":"x","tags":[],"status":"archived","priority":"low","history":[],"zone":"front"}|} with
        | Error [ e ] -> e.Sift.path = [ "status" ] && e.Sift.code = "one_of"
        | _ -> false)

module Later = struct
  type t = { id : string; [@key "id"] rank : int; [@default 1] marks : string list; [@default [ "new" ]] } [@@deriving model]
end

let%test "what is new in a model that has documents already, and an id that is no _id" =
    Sift.decode_json Later.codec {|{"id":"r1"}|} = Ok { Later.id = "r1"; rank = 1; marks = [ "new" ] }
    && Sift.encode_json Later.codec { Later.id = "r1"; rank = 2; marks = [] } = {|{"id":"r1","rank":2,"marks":[]}|}
    && Sift.default Later.codec = { Later.id = ""; rank = 1; marks = [ "new" ] }

module Worded = struct
  type t = {
    name : string; [@trim] [@non_empty "Give the pack a name"] [@max_len (12, "Keep it under 12")]
    plan : string; [@one_of ([ "free"; "pro" ], "Pick Free or Pro")]
    seats : int; [@min (1, "A pack needs a seat")]
    email : string; [@email]
  }
  [@@deriving model]
end

let%test "a rule in your own words" =
  let errs json = match Sift.decode_json Worded.codec json with Error es -> List.map (fun (e : Sift.error) -> (e.code, e.msg)) es | Ok _ -> [] in
  let got = errs {|{"name":"   ","plan":"gold","seats":0,"email":"nope"}|} in
  let long = errs {|{"name":"Sandstone Crew Deluxe","plan":"pro","seats":3,"email":"a@b.co"}|} in
  List.mem ("min_len", "Give the pack a name") got
  && List.mem ("one_of", "Pick Free or Pro") got
  && List.mem ("min", "A pack needs a seat") got
  && List.mem ("pattern", "must be a valid email address") got 
  && long = [ ("max_len", "Keep it under 12") ]

module Card = struct
  type t = {
    facts : string list; [@trim] [@max_len 5] [@min_items (1, "Enter at least one fact")] [@max_items 2]
    tags : string list; [@unique_items]
  }
  [@@deriving model]
end

let%test "the rules of a list, and those of what is in it" =
  let errs json = match Sift.decode_json Card.codec json with Error es -> List.map (fun (e : Sift.error) -> (e.code, e.msg)) es | Ok _ -> [] in
  errs {|{"facts":["one"],"tags":["a","b"]}|} = []
  && List.mem ("min_items", "Enter at least one fact") (errs {|{"facts":[],"tags":[]}|})
  && List.mem ("min_items", "Enter at least one fact") (errs {|{"tags":[]}|}) 
  && List.map fst (errs {|{"facts":["a","b","c"],"tags":[]}|}) = [ "max_items" ]
  && List.map fst (errs {|{"facts":["toolong"],"tags":[]}|}) = [ "max_len" ] 
  && List.map fst (errs {|{"facts":["a"],"tags":["x","x"]}|}) = [ "unique_items" ]
  && (match Sift.validate Card.codec { Card.facts = [ " a " ]; tags = [] } with Ok () -> true | Error _ -> false)

module Board = struct
  type t = { cells : int list list; [@min 0] [@max 9] marks : string option list; moods : string list option [@max_len 5] }
  [@@deriving model]
end

let%test "lists in lists, and the rules are for what is innermost" =
  let board = { Board.cells = [ []; [ 1; 2 ] ]; marks = [ None; Some "x" ]; moods = Some [ "calm" ] } in
  Sift.encode_json Board.codec board = {|{"cells":[[],[1,2]],"marks":[null,"x"],"moods":["calm"]}|}
  && Sift.decode Board.codec (Sift.to_bson Board.codec board) = Ok board
  && (match Sift.encode_checked Board.codec { board with cells = [ [ 1 ]; [ 10 ] ]; moods = Some [ "restless" ] } with
     | Error errors -> List.map (fun (e : Sift.error) -> (String.concat "." e.path, e.code)) errors = [ ("cells.1.0", "max"); ("moods.0", "max_len") ]
     | Ok _ -> false)

type category = Gear | Food [@@deriving model]
type box = Crate [@@deriving model]
type day = Dawn [@@deriving model]

let%test "an enum: its cases, their names and their labels" =
  statuses = [ Open; In_progress; ReviewNeeded; Closed ]
  && List.map status_slug statuses = [ "open"; "in_progress"; "review_needed"; "done" ]
  && List.for_all (fun s -> status_of_slug (status_slug s) = Some s) statuses
  && status_of_slug "Closed" = None
  && List.map status_label statuses = [ "Open"; "In progress"; "Needs review"; "Closed" ]
  && Priority.all = [ Priority.Low; Priority.High ] && Priority.slug Priority.High = "high"
  && Priority.of_slug "low" = Some Priority.Low && Priority.label Priority.Low = "Low"
  && Shelf.zones = [ Shelf.Front; Shelf.Back_room ] && Shelf.zone_of_slug "back-room" = Some Shelf.Back_room
  && categories = [ Gear; Food ] && boxes = [ Crate ] && days = [ Dawn ]

(* more fields than any function for records of a certain size would have *)
module Wide = struct
  type t = {
    a : int; b : int; c : int; d : int; e : int; f : int; g : int; h : int; i : int; j : string; [@trim] k : string option; l : string list; x : int; from : int;
    m_ : int; [@min 1]
  }
  [@@deriving model]
end

let%test "a record of any size, whatever its fields are called" =
  let v = { Wide.a = 1; b = 2; c = 3; d = 4; e = 5; f = 6; g = 7; h = 8; i = 9; j = "j"; k = None; l = [ "l" ]; x = 10; from = 11; m_ = 12 } in
  Sift.decode Wide.codec (Sift.to_bson Wide.codec v) = Ok v
  && Sift.field_names Wide.codec = [ "a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j"; "k"; "l"; "x"; "from"; "m" ]
  && (match Sift.decode_json Wide.codec "{}" with Error errors -> List.length errors = 13 | Ok _ -> false)
