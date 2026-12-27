open Eliom.Content.Html

let string_of_time (hours, minutes) = Printf.sprintf "%02d:%02d" hours minutes

let demo () =
  let clock, time, back_to_hours =
    Ot.Time_picker.make ~init:(10, 30) ~round_5:true ()
  in
  [ clock
  ; F.button
      ~a:[F.a_onclick (fun _ -> back_to_hours ())]
      [F.txt "Change the hour"]
  ; F.p [F.txt "See you at "; R.txt (React.S.map string_of_time time); F.txt "."]
  ]
