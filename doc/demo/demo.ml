(* The live demos of the documentation, in one client-side program without server.
   The fragment of the URL selects a demo (index.html#popup): this is what the
   frames of the documentation show. Without it, the page shows all the demos. *)

open Js_of_ocaml
open Eliom.Content.Html

(* The fragment, the title and the content of each demo *)
let demos =
  [ "carousel", "Ot.Carousel", Carousel.demo
  ; "carousel-tabs", "Ot.Carousel: tabs", Carousel_tabs.demo
  ; "carousel-wheel", "Ot.Carousel: wheel", Carousel_wheel.demo
  ; "popup", "Ot.Popup", Popup.demo
  ; "toggle", "Ot.Toggle", Toggle.demo
  ]

let section (_, title, demo) = F.section [F.h2 [F.txt title]; F.div (demo ())]

let () =
  Eliom.Client.onload (fun () ->
      let body = Manip.Elt.body () in
      let fragment = Url.Current.get_fragment () in
      match List.find_opt (fun (name, _, _) -> name = fragment) demos with
      | Some (_, _, demo) -> Manip.appendChildren body (demo ())
      | None -> Manip.appendChildren body (List.map section demos)
  )
