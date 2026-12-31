open Eliom.Content.Html
module RList = ReactiveData.RList

let colors = [|"firebrick"; "darkgreen"; "steelblue"; "indigo"|]

let page number =
  let color = colors.(number mod Array.length colors) in
  F.div
    ~a:[F.a_style ("background-color: " ^ color)]
    [F.txt (Printf.sprintf "Page %d" number)]

let demo () =
  let numbers, handle = RList.create [1; 2; 3] in
  let length = React.S.map List.length (RList.signal numbers) in
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; vis_elts; _} =
    Ot.Carousel.Reactive.make
      ~a:[F.a_class ["demo-carousel"]]
      ~update (RList.map page numbers)
  in
  (* The buttons only change the list *)
  let last = ref 3 in
  let add insert = incr last; insert !last handle in
  let remove () =
    if RList.value numbers <> [] then RList.remove (React.S.value pos) handle
  in
  let button label action =
    F.button ~a:[F.a_onclick (fun _ -> action ())] [F.txt label]
  in
  [ elt
  ; F.div
      ~a:[F.a_class ["demo-carousel-controls"]]
      [ Ot.Carousel.previous ~a:[F.a_aria "label" ["Previous"]] ~change ~pos []
      ; Ot.Carousel.Reactive.bullets ~change ~pos ~length ~size:vis_elts ()
      ; Ot.Carousel.Reactive.next
          ~a:[F.a_aria "label" ["Next"]]
          ~change ~pos ~vis_elts ~length []
      ]
  ; F.p
      [ button "Add first" (fun () -> add RList.cons)
      ; button "Add last" (fun () -> add RList.snoc)
      ; button "Remove" remove
      ]
  ]
