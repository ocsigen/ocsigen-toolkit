open Eliom.Content.Html

let photos =
  [ "Landscape", 250, "darkgreen"
  ; "Portrait", 110, "firebrick"
  ; "Square", 170, "steelblue"
  ; "Portrait", 110, "indigo"
  ; "Panorama", 320, "teal"
  ; "Square", 170, "sienna"
  ; "Landscape", 250, "darkslategray"
  ]

let page (name, width, color) =
  let style = Printf.sprintf "width: %dpx; background-color: %s" width color in
  F.div ~a:[F.a_style style] [F.txt name]

let demo () =
  let length = List.length photos in
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; vis_elts; _} =
    Ot.Carousel.make
      ~a:[F.a_class ["demo-carousel"]]
      ~page_size:`Variable ~update (List.map page photos)
  in
  [ elt
  ; F.div
      ~a:[F.a_class ["demo-carousel-controls"]]
      [ Ot.Carousel.previous ~a:[F.a_aria "label" ["Previous"]] ~change ~pos []
      ; Ot.Carousel.bullets ~change ~pos ~length ~size:vis_elts ()
      ; Ot.Carousel.next
          ~a:[F.a_aria "label" ["Next"]]
          ~change ~pos ~vis_elts ~length []
      ]
  ]
