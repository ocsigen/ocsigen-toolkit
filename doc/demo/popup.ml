open Eliom.Content.Html
open Lwt.Syntax

let open_popup () =
  let* _ =
    Ot.Popup.popup
      ~close_button:[F.txt "×"]
      ~close_on_background_click:true
      (fun close ->
        Lwt.return
          (F.div
             [ F.p [F.txt "Click outside or press Escape to close me."]
             ; F.button ~a:[F.a_onclick (fun _ -> Lwt.async close)] [F.txt "OK"]
             ]
          )
      )
  in
  Lwt.return_unit

let demo () =
  let answer, set_answer = React.S.create "" in
  let ask () =
    let* tea =
      Ot.Popup.confirm
        [F.p [F.txt "Would you like some tea?"]]
        [F.txt "Yes"]
        [F.txt "No"]
    in
    set_answer (if tea then "Tea it is." else "No tea, then.");
    Lwt.return_unit
  in
  let button action label =
    F.button ~a:[F.a_onclick (fun _ -> Lwt.async action)] [F.txt label]
  in
  [ button open_popup "Open a popup"
  ; button ask "Ask a question"
  ; F.p [R.txt answer]
  ]
