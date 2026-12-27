open Eliom.Content.Html

let tabs =
  [ ( "Ingredients"
    , [ "250 g of flour"
      ; "4 eggs"
      ; "50 cl of milk"
      ; "50 g of melted butter"
      ; "A pinch of salt"
      ] )
  ; ( "Recipe"
    , [ "Mix the flour and the salt, and make a well in the middle."
      ; "Break the eggs into the well, and mix from the middle."
      ; "Pour the milk little by little while mixing, to avoid lumps."
      ; "Add the melted butter, and let the batter rest for one hour."
      ; "Pour a small ladle of batter in a hot pan, and spread it."
      ; "Turn the crêpe over when its edge is golden."
      ] )
  ; "Advice", ["The first crêpe is always a failure. Eat it anyway."]
  ]

let page lines = F.div (List.map (fun line -> F.p [F.txt line]) lines)

let demo () =
  let titles = List.map (fun (title, _) -> [F.txt title]) tabs in
  let pages = List.map (fun (_, lines) -> page lines) tabs in
  let update, change = React.E.create () in
  let header = D.div ~a:[D.a_class ["demo-tabs-header"]] [] in
  let header_bottom () =
    int_of_float (Ot.Size.client_bottom (To_dom.of_div header))
  in
  (* The window scrolls, not the pages: each tab keeps its own position *)
  let {Ot.Carousel.elt; pos; swipe_pos; _} =
    Ot.Carousel.make ~update ~full_height:(`Header header_bottom) pages
  in
  Manip.appendChild header
    (Ot.Carousel.ribbon ~change ~pos ~cursor:swipe_pos titles);
  let box =
    D.div
      ~a:
        [ D.a_class ["demo-tabs"]
        ; D.a_role ["group"]
        ; D.a_aria "label" ["Pancakes"]
        ; D.a_tabindex 0
        ]
      [header; elt]
  in
  Lwt.async (fun () -> Ot.Carousel.bind_arrow_keys ~change (To_dom.of_div box));
  [box]
