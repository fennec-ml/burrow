let forks () = !Query.Id.forks ()

let once make =
  let made = Atomic.make (forks (), make ()) in
  let rec get () =
    let ((since, it) as before) = Atomic.get made and now = forks () in
    if since = now then it
    else begin
      ignore (Atomic.compare_and_set made before (now, make ()));
      get ()
    end
  in
  get
