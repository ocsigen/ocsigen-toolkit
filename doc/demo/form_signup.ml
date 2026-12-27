open Js_of_ocaml
open Eliom.Content.Html

(* In characters, not in bytes *)
let length text = (Js.string text)##.length

let demo () =
  let name, (name_value, _) =
    Ot.Form.reactive_input
      ~a:[F.a_placeholder "Name"; F.a_aria "label" ["Name"]]
      ()
  in
  let password, input, _ =
    Ot.Form.password_input
      ~a:[F.a_aria "label" ["Password"]]
      ~placeholder:"Password, 8 characters or more" ()
  in
  let password_value, _ = Ot.Form.reactify_input input in
  let terms = Ot.Form.reactive_checkbox [F.txt "I accept the terms"] in
  let incomplete =
    React.S.l3
      (fun name password terms ->
        String.trim name = "" || length password < 8 || not terms
      )
      name_value password_value terms#value
  in
  let message, set_message = React.S.create "" in
  let sign_up _ = set_message ("Welcome, " ^ React.S.value name_value ^ "!") in
  [ F.div
      ~a:[F.a_class ["demo-form"]]
      [ name
      ; password
      ; terms#label
      ; Ot.Form.disableable_button
          ~a:[F.a_onclick sign_up]
          ~disabled:incomplete
          [F.txt "Sign up"]
      ; F.p [R.txt message]
      ]
  ]
