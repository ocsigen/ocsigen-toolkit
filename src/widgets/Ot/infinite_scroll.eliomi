(* Ocsigen Toolkit
 * http://www.ocsigen.org/ocsigen-toolkit
 *
 * Copyright (C) 2026
 *      Vincent Balat
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

[%%shared.start]

(** {2 Infinite scroll}

    A list that loads more elements when the user gets near its end.

    {3 Example}

    Scroll this list: it has 100 messages, loaded 20 at a time.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#infinite-scroll" title="Live demo of Ot.Infinite_scroll" width=375 height=280 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#infinite-scroll}Open the demo in its own page}

    The function [load] returns the next elements, or an empty list at the end.
    Here the list is empty at the beginning, and the client loads the first
    elements too.

    {@ocaml file=infinite_scroll.ml[
    open Eliom.Content.Html
    open Lwt.Syntax

    let total = 100
    let step = 20

    let demo () =
      let loaded = ref 0 in
      let load () =
        if !loaded >= total
        then Lwt.return_nil
        else
          (* In a real application, this is a request to a server *)
          let+ () = Js_of_ocaml_lwt.Lwt_js.sleep 0.7 in
          let first = !loaded + 1 in
          loaded := !loaded + step;
          List.init step (fun i ->
              F.p [F.txt (Printf.sprintf "Message %d" (first + i))]
          )
      in
      [Ot.Infinite_scroll.make [] load]
    ]}

    {3 In a client-server application}

    The first elements can come with the page. [get_items position] returns the
    elements that follow the first [position] ones. It can be called from both
    sides (for example an RPC). The next elements are loaded by the client:

    {[
      let%shared display_item item = Eliom.Content.Html.F.(p [txt item])

      let%shared item_list () =
        let%lwt items = get_items 0 in
        let load =
          [%client
            let position = ref ~%(List.length items) in
            fun () ->
              let%lwt items = get_items !position in
              position := !position + List.length items;
              Lwt.return (List.map display_item items)]
        in
        Lwt.return
          (Ot.Infinite_scroll.make (List.map display_item items) load)
    ]}

    {3 Loading}

    The [load] function is called when the end of the list is visible, or less
    than [distance] pixels below the visible part of the page (200 by default).
    It is called again as long as this is the case, for example if the first
    elements do not fill the page. There is never more than one call at a time.
    Nothing is loaded while the list is not displayed ([display: none]), or in
    a page of a horizontal {!Ot.Carousel} that is not visible.

    The list can also be inside an element that scrolls. In that case, browsers
    without the [scrollMargin] option of [IntersectionObserver] (before Chrome
    120, Firefox 141 and Safari 26) ignore [distance]: they load the next
    elements only when the end of the list is visible.

    During a call, the result of [spinner] is displayed after the list. By
    default, it is the spinner of {!Ot.Spinner}.

    If [load] fails, the error is written in the console and the result of
    [fail exn ~retry] is displayed after the list. Nothing more is loaded until
    [retry] is called. The default is a button with class
    [ot-infinite-scroll-retry] and the English label "Retry". Use [fail] to
    translate it.

    [load], [spinner] and [fail] are client values: write [[%client ...]] in
    server or shared code, and give the function itself in client code.

    To start again from the beginning, for example when a filter changes,
    replace the element returned by {!make} by the result of a new call. With
    {!bind} and {!bind_raw}, replace the parent of [container].

    If the user leaves the page and comes back, the list contains only the first
    elements again, unless you keep the page with
    [Eliom.Client.push_history_dom].

    {3 Style}

    Use the CSS file [ot_infinite_scroll.css], with [ot_spinner.css] and
    [ot_icons.css] for the default spinner. An element with class
    [ot-infinite-scroll-bottom] is inserted just after the list, to display the
    spinner and the error. It is removed once everything is loaded. *)

val make :
     ?a:[< Html_types.div_attrib] Eliom.Content.Html.attrib list
  -> ?distance:int
  -> ?spinner:
       (unit -> Html_types.div_content Eliom.Content.Html.elt list)
       Eliom.Client_value.t
  -> ?fail:
       (   exn
        -> retry:(unit -> unit)
        -> Html_types.div_content Eliom.Content.Html.elt list
       )
       Eliom.Client_value.t
  -> [< Html_types.div_content] Eliom.Content.Html.elt list
  -> (unit -> Html_types.div_content Eliom.Content.Html.elt list Lwt.t)
     Eliom.Client_value.t
  -> [> `Div] Eliom.Content.Html.elt
(** [make contents load] displays [contents], followed by the elements returned
    by the successive calls to [load], until it returns an empty list.
    [contents] can be empty: the first elements are then loaded by the client.

    An empty list ends the list for good: [load] must not return one while
    elements remain. If you already know that a call returns the last elements,
    remember it, and return an empty list the next time without a request.

    The elements are in a [div] with class [ot-infinite-scroll-contents], inside
    the returned element, which has class [ot-infinite-scroll] and the
    attributes [a]. *)

val bind :
     ?distance:int
  -> ?spinner:
       (unit -> Html_types.div_content Eliom.Content.Html.elt list)
       Eliom.Client_value.t
  -> ?fail:
       (   exn
        -> retry:(unit -> unit)
        -> Html_types.div_content Eliom.Content.Html.elt list
       )
       Eliom.Client_value.t
  -> container:[`Div] Eliom.Content.Html.elt
  -> (unit -> Html_types.div_content Eliom.Content.Html.elt list Lwt.t)
     Eliom.Client_value.t
  -> unit
(** [bind ~container load] is like {!make}, for an existing list: the elements
    returned by [load] are added at the end of [container], which must be a
    D-node. Call it only once for a given [container].

    The element that displays the spinner is inserted in the parent of
    [container], just after it. It must be displayed below the list: the parent
    must not be a flex row or a grid, for example. The parent must not have
    reactive children either, and must be inside the element that scrolls, or be
    this element. If necessary, put [container] alone in a [div]. *)

val bind_raw :
     ?distance:int
  -> ?spinner:
       (unit -> Html_types.div_content Eliom.Content.Html.elt list)
       Eliom.Client_value.t
  -> ?fail:
       (   exn
        -> retry:(unit -> unit)
        -> Html_types.div_content Eliom.Content.Html.elt list
       )
       Eliom.Client_value.t
  -> container:[< Html_types.flow5] Eliom.Content.Html.elt
  -> (unit -> bool Lwt.t) Eliom.Client_value.t
  -> unit
(** [bind_raw ~container load] is like {!bind}, but [load] adds the new elements
    itself, and returns [false] if there is nothing more to load. Use it if
    [container] is not a [div] (for example a [ul]), or if its contents are
    reactive: [load] then updates the reactive list. *)
