open Eliom.Content.Html

let page color =
  F.div ~a:[F.a_style ("background-color: " ^ color)] [F.txt color]

let demo () =
  let pages = List.map page ["firebrick"; "darkgreen"; "steelblue"; "indigo"] in
  let length = List.length pages in
  (* [change] moves the carousel, through the event [update] *)
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; vis_elts; _} =
    Ot.Carousel.make ~a:[F.a_class ["demo-carousel"]] ~update pages
  in
  let box =
    D.div
      ~a:[D.a_role ["group"]; D.a_aria "label" ["Colors"]; D.a_tabindex 0]
      [ elt
      ; F.div
          ~a:[F.a_class ["demo-carousel-controls"]]
          [ Ot.Carousel.previous
              ~a:[F.a_aria "label" ["Previous"]]
              ~change ~pos []
          ; Ot.Carousel.bullets ~change ~pos ~length ~size:vis_elts ()
          ; Ot.Carousel.next
              ~a:[F.a_aria "label" ["Next"]]
              ~change ~pos ~vis_elts ~length []
          ]
      ]
  in
  (* The arrow keys work when the focus is in the box *)
  Lwt.async (fun () -> Ot.Carousel.bind_arrow_keys ~change (To_dom.of_div box));
  [box]
