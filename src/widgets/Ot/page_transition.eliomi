[%%shared.start]

(** {2 Page transition}

    This widget helps realize page transition with screenshots. It animates the
    change of page of an Eliom application, as in a mobile application: the new
    page slides over a picture of the old one, and goes back the other way when
    the user goes back in the history.

    The program gives the picture. In a mobile application, a plugin can take a
    screenshot. In this example, it is a copy of the elements of the page. If
    the plugin returns the address of an image, use the function
    [install_global_handler_withURI]: it needs no functor. This module exists
    only in the browser.

    {@ocaml file=page_transition.ml[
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
    ]}

    [ot_page_transition.css] is required.

    There is no live demo, because the demos of this documentation are programs
    with only one page. *)

[%%client.start]

(** The type of animation. [Nil] means there is no animation.
    [Forward] means going forward in history or loading a new page.
    Normally we will see a page come from the right side and cover
    the current page. [Backward] means going backward in history. In
    this case, the current page moves to the right side in order to
    display the page covered by it. *)
type animation = Nil | Forward | Backward

(** Suppose that screenshots are stored in objects of type [screenshot].
    Users need to provide a module which specifies the type screenshot
    (e.g. string) and a function [screenshot_container] that creates
    a html element from the screenshot. This element must have DOM semantics
    (module [Eliom.Content.Html.D]): the widget changes its classes.
*)
module type PAGE_TRANSITION_CONF = sig
  type screenshot

  val screenshot_container :
    screenshot option -> Html_types.div_content Eliom.Content.Html.elt
end

(** [install_global_handler t take_screenshot animation_type]
    creates a global onchangepage handler which is registered
    recursively and applies to all pages. [t] is the transition duration
    of the animation. [take_screenshot callback] takes a screenshot
    of the current page and then calls [callback]. A callback function
    is used here because [take_screenshot] is usually asynchronous.
    [animation_type ev] decides the type of the animation of page
    transition in an onchangepage event.

    TODO: we can avoid the callback function by transforming
    [take_screenshot] to a function of type [unit -> screenshot Lwt.t]*)
module Make
    (Conf : PAGE_TRANSITION_CONF) : sig
  type screenshot

  val install_global_handler :
       ?transition_duration:float
    -> take_screenshot:((screenshot -> unit) -> unit)
    -> animation_type:(Eliom.Client.changepage_event -> animation)
    -> unit
    -> unit
end
with type screenshot = Conf.screenshot

val install_global_handler_withURI :
     ?transition_duration:float
  -> take_screenshot:((string -> unit) -> unit)
  -> animation_type:(Eliom.Client.changepage_event -> animation)
  -> unit
  -> unit
(** [install_global_handler_withURI] enables you to skip the step of
    creating a module of type [PAGE_TRANSITION_CONF] when screenshots
    are stored as a data uri. *)
