open Eliom.Content.Html

let days =
  [| "Monday"
   ; "Tuesday"
   ; "Wednesday"
   ; "Thursday"
   ; "Friday"
   ; "Saturday"
   ; "Sunday"
  |]

let demo () =
  let range, day =
    Ot.Range.make ~txt_up:"▲" ~txt_down:"▼" ~f:(Array.get days)
      (Array.length days)
  in
  [ range
  ; F.p
      [F.txt "See you on "; R.txt (React.S.map (Array.get days) day); F.txt "."]
  ]
