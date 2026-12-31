open Eliom.Content.Html

let icons =
  [ "user", Ot.Icons.F.user ()
  ; "config", Ot.Icons.F.config ()
  ; "question", Ot.Icons.F.question ()
  ; "close", Ot.Icons.F.close ()
  ; "signout", Ot.Icons.F.signout ()
  ; "shutdown", Ot.Icons.F.shutdown ()
  ; "spinner", Ot.Icons.F.spinner ()
  ; "plus", Ot.Icons.F.plus ()
  ]

let demo () =
  let show (name, icon) = F.div [icon; F.div [F.txt name]] in
  [F.div ~a:[F.a_class ["demo-icons"]] (List.map show icons)]
