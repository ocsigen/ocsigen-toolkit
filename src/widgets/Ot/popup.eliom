[%%shared
(* Ocsigen
 * http://www.ocsigen.org
 *
 * Copyright (C) 2015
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
open Eliom.Content.Html]

[%%shared open Eliom.Content.Html.F]

open%client Js_of_ocaml
open%client Lwt.Syntax

[%%client open Js_of_ocaml_lwt]

let%shared hcf ?(a = []) ?(header = []) ?(footer = []) content =
  D.section
    ~a:(a_class ["ot-hcf"] :: (a :> Html_types.div_attrib attrib list))
    [ F.header ~a:[a_class ["ot-hcf-header"]] header
    ; div ~a:[a_class ["ot-hcf-content"]] content
    ; F.footer ~a:[a_class ["ot-hcf-footer"]] footer
    ]

let%client disable_page_scroll, enable_page_scroll =
  let scroll_pos = ref None in
  let html () =
    Js.Opt.to_option
    @@ Js.Opt.map
         (Dom_html.CoerceTo.html Dom_html.document##.documentElement)
         Of_dom.of_html
  in
  let html_ManipClass_add html cl =
    match html with Some html -> Manip.Class.add html cl | None -> ()
  in
  let html_ManipClass_remove html cl =
    match html with Some html -> Manip.Class.remove html cl | None -> ()
  in
  ( (fun () ->
      if !scroll_pos = None
      then (
        (* [pageYOffset] is a float (it is fractional whenever the device
           pixel ratio is): read it as a JS number. Under wasm_of_ocaml,
           reading it directly as an [int] traps with "bad cast" as soon
           as the value is fractional. *)
        let pos =
          Js.float_of_number (Js.Unsafe.coerce Dom_html.window)##.pageYOffset
        in
        scroll_pos := Some pos;
        html_ManipClass_add (html ()) "ot-with-popup";
        Dom_html.document##.body##.style##.top
        := Js.string (Printf.sprintf "%gpx" (-.pos))
      )
    )
  , fun () ->
      match !scroll_pos with
      | None -> ()
      | Some pos ->
          html_ManipClass_remove (html ()) "ot-with-popup";
          Dom_html.document##.body##.style##.top := Js.string "";
          Dom_html.window##scrollTo (Js.float 0.) (Js.float pos);
          scroll_pos := None )

let%client popup
    ?(a = [])
    ?(enable_scrolling_hack = true)
    ?close_button
    ?confirmation_onclose
    ?(onclose = fun () -> Lwt.return_unit)
    ?(close_on_background_click = false)
    ?(close_on_escape = close_button <> None)
    gen_content =
  let a = (a :> Html_types.div_attrib attrib list) in
  let gen_content =
    (gen_content :> (unit -> unit Lwt.t) -> Html_types.div_content elt Lwt.t)
  in
  let popup = ref None in
  let stop, stop_thread = React.E.create () in
  Eliom.Client.Page_status.onactive ~stop (fun () ->
      if enable_scrolling_hack then disable_page_scroll ()
  );
  let reset () = if enable_scrolling_hack then enable_page_scroll () in
  let do_close () =
    if
      (Dom_html.document##getElementsByClassName (Js.string "ot-popup"))##.length
      = 1
    then reset ();
    let () = Option.iter Manip.removeSelf !popup in
    stop_thread (); onclose ()
  in
  Eliom.Client.Page_status.oninactive ~stop reset;
  let close () =
    match confirmation_onclose with
    | None -> do_close ()
    | Some f ->
        Lwt.bind (f ()) (function
          | true -> do_close ()
          | false -> Lwt.return_unit
        )
  in
  (* FIXME: use a list for gen_content return type *)
  let* c =
    Spinner.with_spinner
      ~a:[a_class ["ot-popup-content"]]
      (Lwt.map (fun x -> [x]) (gen_content do_close))
  in
  let content = [c] in
  let content =
    match close_button with
    | Some but ->
        button
          ~a:
            [ a_button_type `Button
            ; a_class ["ot-popup-close"]
            ; a_onclick (fun _ev -> Lwt.async (fun () -> close ()))
            ]
          but
        :: content
    | None -> content
  in
  let pop = D.div ~a:[a_class ["ot-popup"]] content in
  let box = D.div ~a:(a_class ["ot-popup-background"] :: a) [pop] in
  let box_dom = Eliom.Content.Html.To_dom.of_element box in
  if close_on_background_click
  then
    Eliom.Client.Page_status.while_active ~stop (fun () ->
        (* Close the popup when user clicks on background. Some browsers also
           send this click if the button is pressed in the popup and released on
           the background, for example to select text. *)
        let on_background event = event##.target = Js.some box_dom in
        let pressed_inside = ref false in
        Lwt.join
          [ Lwt_js_events.mousedowns ~use_capture:true box_dom (fun event _ ->
                pressed_inside := not (on_background event);
                Lwt.return_unit
            )
          ; Lwt_js_events.clicks box_dom (fun event _ ->
                if on_background event && not !pressed_inside
                then close ()
                else Lwt.return_unit
            )
          ]
    );
  (* Popups are added at the end of the body: the last one is above the others *)
  let is_last () =
    let popups =
      Dom_html.document##getElementsByClassName (Js.string "ot-popup-background")
    in
    popups##item (popups##.length - 1) = Js.some box_dom
  in
  if close_on_escape
  then
    Eliom.Client.Page_status.while_active ~stop (fun () ->
        Lwt_js_events.keydowns Dom_html.window @@ fun ev _ ->
        if
          ev##.keyCode = 27
          && (not (Js.to_bool ev##.defaultPrevented))
          && is_last ()
        then (
          (* So that the popup below, which is now the last one, ignores this
             event if it receives it later *)
          Dom.preventDefault ev;
          close ()
        )
        else Lwt.return_unit
    );
  popup := Some box;
  Manip.appendToBody box;
  Lwt.return box

let%client ask_question ?a ?a_hcf ~header ~buttons contents =
  let t, w = Lwt.wait () in
  let* _ =
    popup ?a (fun do_close ->
        let answers =
          List.map
            (fun (content, action, btn_class) ->
              let btn = D.Raw.button ~a:[a_class btn_class] content in
              (* Onlick, give t the selected value
                and close question popup. *)
              Lwt.async (fun () ->
                  Lwt_js_events.clicks (To_dom.of_element btn) (fun _ _ ->
                      let* r = action () in
                      let* result = do_close () in
                      Lwt.wakeup w r; Lwt.return result
                  )
              );
              btn
            )
            buttons
        in
        Lwt.return (hcf ?a:a_hcf ~header ~footer:answers contents)
    )
  in
  t

let%client confirm ?(a = []) question yes no =
  let a = (a :> Html_types.div_attrib attrib list) in
  ask_question
    ~a:(a_class ["ot-popup-confirmation"] :: a)
    ~header:question
    ~buttons:
      [ yes, (fun () -> Lwt.return_true), ["ot-popup-yes"]
      ; no, (fun () -> Lwt.return_false), ["ot-popup-no"]
      ]
    []

let%client new_question_id =
  let last = ref 0 in
  fun () ->
    incr last;
    Printf.sprintf "ot-popup-question-%d" !last

let%client prompt ?(a = []) ?(a_inp = []) ?(value = "") question ok cancel =
  let a = (a :> Html_types.div_attrib attrib list) in
  let a_inp = (a_inp :> Html_types.input_attrib attrib list) in
  let question = (question :> Html_types.div_content elt list) in
  let question_id = new_question_id () in
  let input =
    D.Raw.input
      ~a:(a_value value :: a_aria "labelledby" [question_id] :: a_inp)
      ()
  in
  let answer = ref None in
  let t, w = Lwt.wait () in
  let* _ =
    popup
      ~a:(a_class ["ot-popup-prompt"] :: a)
      ~close_on_escape:true
      ~onclose:(fun () -> Lwt.wakeup w !answer; Lwt.return_unit)
      (fun do_close ->
        let validate ev =
          Dom.preventDefault ev;
          answer := Some (Js.to_string (To_dom.of_input input)##.value);
          Lwt.async do_close
        in
        (* A form, so that the browser handles the Enter key and the validation
           attributes of the input *)
        Lwt.return
          (F.Raw.form
             ~a:[a_class ["ot-popup-prompt-form"]; a_onsubmit validate]
             [ hcf
                 ~header:[div ~a:[a_id question_id] question]
                 ~footer:
                   [ F.Raw.button
                       ~a:[a_button_type `Submit; a_class ["ot-popup-yes"]]
                       ok
                   ; F.Raw.button
                       ~a:
                         [ a_button_type `Button
                         ; a_class ["ot-popup-no"]
                         ; a_onclick (fun _ -> Lwt.async do_close)
                         ]
                       cancel
                   ]
                 [input]
             ]
          )
      )
  in
  let input = To_dom.of_input input in
  input##focus; input##select; t
