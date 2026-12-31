open Eliom.Content.Html

let string_of_date (year, month, day) =
  Printf.sprintf "%04d-%02d-%02d" year month day

let demo () =
  let calendar, date = Ot.Calendar.make_date_picker () in
  [ calendar
  ; F.p [F.txt "You chose "; R.txt (React.S.map string_of_date date); F.txt "."]
  ]
