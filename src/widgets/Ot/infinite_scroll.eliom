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

open%client Js_of_ocaml
open%client Lwt.Syntax
open%shared Eliom.Content.Html

(* The part of the element that must be visible. It is not 0 because an element
   that only touches the edge of the visible part, like the next page of a
   carousel, is intersecting, with ratio 0. *)
let%client threshold = 0.01

(* [scrollMargin] is for the page and the elements that scroll in it. Older
   browsers only have [rootMargin], for the page. Do not set both: on the page,
   they add up. [scrollMargin] is not in the interface of js_of_ocaml yet. *)
let%client set_distance options distance =
  let margin = Js.string (Printf.sprintf "0px 0px %dpx 0px" distance) in
  let has_scroll_margin : bool Js.t =
    Js.Unsafe.meth_call
      (Js.Unsafe.get IntersectionObserver.intersectionObserver
         (Js.string "prototype")
      )
      "hasOwnProperty"
      [|Js.Unsafe.inject (Js.string "scrollMargin")|]
  in
  if Js.to_bool has_scroll_margin
  then Js.Unsafe.set options (Js.string "scrollMargin") margin
  else options##.rootMargin := margin

(* Fulfilled as soon as [elt] is visible, or less than [distance] pixels below
   the visible part of the page or of an element that scrolls. *)
let%client visible ~distance elt =
  let options = IntersectionObserver.empty_intersection_observer_options () in
  set_distance options distance;
  options##.threshold := Js.array [|Js.float threshold|];
  let promise, resolver = Lwt.wait () in
  let handler entries observer =
    if
      Array.exists
        (fun entry ->
          (* Half of it, in case the browser rounds the ratio *)
          Js.to_float entry##.intersectionRatio > threshold /. 2.
        )
        (Js.to_array entries)
    then (observer##disconnect; Lwt.wakeup resolver ())
  in
  let observer =
    new%js IntersectionObserver.intersectionObserver
      (Js.wrap_callback handler) options
  in
  observer##observe elt;
  promise

let%client default_fail _ ~retry =
  [ F.button
      ~a:
        [ F.a_class ["ot-infinite-scroll-retry"]
        ; F.a_button_type `Button
        ; F.a_title "Retry"
        ; F.a_aria "label" ["Retry"]
        ; F.a_onclick (fun _ -> retry ())
        ]
      [F.txt "\u{21bb}"]
  ]

(* Calls [load], with a spinner in [bottom], until it succeeds. *)
let%client rec load_next ~spinner ~fail ~bottom load =
  let result =
    Lwt.catch
      (fun () -> Lwt.map Result.ok (load ()))
      (fun exn -> Lwt.return_error exn)
  in
  (* Its content is empty: it is only used to display the spinner *)
  Manip.replaceChildren bottom
    [ Spinner.with_spinner_no_lwt
        ?spinner:(Option.map (fun spinner -> spinner ()) spinner)
        (Lwt.map (fun _ -> []) result)
    ];
  let* result = result in
  match result with
  | Ok continue ->
      Manip.removeChildren bottom;
      Lwt.return continue
  | Error exn ->
      Console.console##error
        (Js.string ("Ot.Infinite_scroll: " ^ Printexc.to_string exn));
      let retried, resolver = Lwt.wait () in
      let retry () = if Lwt.is_sleeping retried then Lwt.wakeup resolver () in
      Manip.replaceChildren bottom (fail exn ~retry);
      let* () = retried in
      load_next ~spinner ~fail ~bottom load

let%client run ~distance ~spinner ~fail ~container load =
  let container = To_dom.of_element container in
  let* () = Nodeready.nodeready container in
  let bottom =
    D.div ~a:[D.a_class ["ot-infinite-scroll-bottom"]; D.a_role ["status"]] []
  in
  let bottom_dom = To_dom.of_element bottom in
  (* It must have a height, see [threshold] *)
  bottom_dom##.style##.minHeight := Js.string "1px";
  let rec loop () =
    let* () = visible ~distance bottom_dom in
    (* The application may have removed the container, but not [bottom] *)
    let* continue =
      if Js.Opt.strict_equals container##.parentNode bottom_dom##.parentNode
      then load_next ~spinner ~fail ~bottom load
      else Lwt.return_false
    in
    if continue then loop () else (Manip.removeSelf bottom; Lwt.return_unit)
  in
  Js.Opt.case container##.parentNode
    (fun () ->
      (* The page was left before the list was displayed (see Nodeready) *)
      Lwt.return_unit
    )
    (fun parent ->
      Dom.insertBefore parent bottom_dom container##.nextSibling;
      loop ()
    )

let%shared bind_raw
    ?(distance = 200)
    ?(spinner :
       (unit -> Html_types.div_content elt list) Eliom.Client_value.t option
       )
    ?(fail :
       (exn -> retry:(unit -> unit) -> Html_types.div_content elt list)
       Eliom.Client_value.t
       option
       )
    ~(container : [< Html_types.flow5] elt)
    (load : (unit -> bool Lwt.t) Eliom.Client_value.t) =
  let container = (container :> Html_types.flow5 elt) in
  ignore
    [%client
      ( Lwt.async (fun () ->
            run ~distance:~%distance ~spinner:~%spinner
              ~fail:(Option.value ~default:default_fail ~%fail)
              ~container:~%container ~%load
        )
        : unit
      )]

let%shared bind
    ?distance
    ?spinner
    ?fail
    ~(container : [`Div] elt)
    (load : (unit -> Html_types.div_content elt list Lwt.t) Eliom.Client_value.t)
    =
  bind_raw ?distance ?spinner ?fail ~container
    [%client
      fun () ->
        let* elts = ~%load () in
        Manip.appendChildren ~%container elts;
        Lwt.return (match elts with [] -> false | _ :: _ -> true)]

let%shared make ?(a = []) ?distance ?spinner ?fail contents load =
  let container =
    D.div
      ~a:[D.a_class ["ot-infinite-scroll-contents"]]
      (contents :> Html_types.div_content elt list)
  in
  bind ?distance ?spinner ?fail ~container load;
  F.div
    ~a:
      (F.a_class ["ot-infinite-scroll"]
      :: (a :> Html_types.div_attrib attrib list)
      )
    [container]
