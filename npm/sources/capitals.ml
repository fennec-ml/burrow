external of_javascript : unit -> int array = "burrow_capitals"

let table = lazy (of_javascript ())
