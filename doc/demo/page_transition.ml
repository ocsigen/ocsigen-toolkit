open Js_of_ocaml
open Eliom.Content.Html

module Transition = Ot.Page_transition.Make (struct
  type screenshot = Dom_html.element Js.t

  let screenshot_container screenshot =
    D.div
      ~a:[D.a_class ["ot-page-transition-ss-container"]]
      (List.map Of_dom.of_element (Option.to_list screenshot))
end)

(* The "screenshot" is a copy of the elements of the page, at the position where the
   page is scrolled, on the background of the page (white here) *)
let take_screenshot callback =
  let copy = Dom_html.createDiv Dom_html.document in
  let style = copy##.style in
  let _, scroll = Dom_html.getDocumentScroll () in
  style##.position := Js.string "absolute";
  style##.width := Js.string "100%";
  style##.minHeight := Js.string "100%";
  style##.top := Js.string (Printf.sprintf "%.0fpx" (-.scroll));
  style##.backgroundColor := Js.string "white";
  List.iter
    (fun node -> Dom.appendChild copy (node##cloneNode Js._true))
    (Dom.list_of_nodeList Dom_html.document##.body##.childNodes);
  callback (copy :> Dom_html.element Js.t)

(* Backward when the user comes back to a page of the history *)
let animation_type {Eliom.Client.target_id; origin_id; _} =
  match target_id with
  | Some id when id < origin_id -> Ot.Page_transition.Backward
  | _ -> Ot.Page_transition.Forward

(* To call once, when the client-side program starts *)
let install () =
  Transition.install_global_handler ~take_screenshot ~animation_type ()
