open Eliom.Content.Html

let demo () =
  let update, move = React.E.create () in
  let tongue =
    Ot.Tongue.tongue ~side:`Bottom
      ~stops:[`Px 70; `Full_content]
      ~init:(`Px 70) ~update
      [ F.div
          ~a:[F.a_class ["demo-tongue"]]
          [ F.p [F.txt "Drag me up and down with your finger,"]
          ; F.p [F.txt "or use the buttons."]
          ]
      ]
  in
  [ F.button ~a:[F.a_onclick (fun _ -> move `Full_content)] [F.txt "Open"]
  ; F.button ~a:[F.a_onclick (fun _ -> move (`Px 70))] [F.txt "Close"]
  ; (tongue.Ot.Tongue.elt :> Html_types.div_content elt)
  ]
