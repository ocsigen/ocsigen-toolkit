open Eliom.Content.Html

let hours = List.init 24 (Printf.sprintf "%02d:00")

let demo () =
  let faces = List.map (fun hour -> F.div [F.txt hour]) hours in
  let update, change = React.E.create () in
  let wheel, pos, _ = Ot.Carousel.wheel ~loop:true ~update ~position:10 faces in
  let hour = React.S.map (List.nth hours) pos in
  [ F.div
      ~a:[F.a_class ["demo-wheel"]]
      [ wheel
      ; F.div
          [ Ot.Carousel.previous
              ~a:[F.a_aria "label" ["Earlier"]]
              ~loop:true ~change ~pos []
          ; Ot.Carousel.next
              ~a:[F.a_aria "label" ["Later"]]
              ~loop:true ~change ~pos ~vis_elts:(React.S.const 1)
              ~length:(List.length hours) []
          ]
      ]
  ; F.p [F.txt "See you at "; R.txt hour; F.txt "."]
  ]
