[%%shared
(* Ocsigen
 * http://www.ocsigen.org
 *
 * Copyright (C) 2015-09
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

let%client bind_click_outside bckgrnd elt close =
  Lwt.async (fun () ->
      let* ev =
        Lib.click_outside ~use_capture:true
          ~inside:(To_dom.of_element bckgrnd)
          (To_dom.of_element elt)
      in
      Dom_html.stopPropagation ev;
      close ();
      Lwt.return_unit
  )

let%client html () =
  Js.Opt.to_option
  @@ Js.Opt.map
       (Dom_html.CoerceTo.html Dom_html.document##.documentElement)
       Of_dom.of_html

let%client html_ManipClass_add cl =
  match html () with Some html -> Manip.Class.add html cl | None -> ()

let%client html_ManipClass_remove cl =
  match html () with Some html -> Manip.Class.remove html cl | None -> ()

let%client add_class elt str =
  Manip.Class.add elt ("ot-dr-" ^ str);
  html_ManipClass_add @@ "ot-drawer-" ^ str

let%client remove_class elt str =
  Manip.Class.remove elt ("ot-dr-" ^ str);
  html_ManipClass_remove @@ "ot-drawer-" ^ str

(* The time in seconds used to guess where a released drawer would go at its
   current speed *)
let%client projection = 0.2

(* Returns [(drawer, open_drawer, close_drawer)]
 * [ drawer ] DOM element
 * [ open_drawer ] function to open the drawer
 * [ close_drawer ] function to close the drawer *)
let%shared drawer
    ?(a = [])
    ?(position = `Left)
    ?(opened = false)
    ?(swipe = true)
    ?(transition_duration = 0.3)
    ?(onclose : (unit -> unit) Eliom.Client_value.t option)
    ?(onopen : (unit -> unit) Eliom.Client_value.t option)
    ?(wrap_close = fun f -> f)
    ?(wrap_open = fun f -> f)
    content =
  let scroll_pos = ref 0. in
  let a = (a :> Html_types.div_attrib attrib list) in
  let toggle_button =
    D.Form.button_no_value ~button_type:`Button
      ~a:[a_class ["ot-dr-toggle-button"]]
      []
  in
  let d =
    D.div
      ~a:
        [ a_class
            [ "ot-drawer"
            ; ( match position with
              | `Top -> "ot-dr-top"
              | `Right -> "ot-dr-right"
              | `Bottom -> "ot-dr-bottom"
              | `Left -> "ot-dr-left"
              )
            ]
        ]
      (toggle_button :: (content :> Html_types.div_content elt list))
  in
  let bckgrnd_init_class = if opened then ["ot-dr-open"] else [] in
  let bckgrnd =
    D.div ~a:(a_class ("ot-drawer-bckgrnd" :: bckgrnd_init_class) :: a) [d]
  in
  let axis, sign =
    (* An open drawer is at its size times [sign] from its closed position *)
    match position with
    | `Left -> `X, 1.
    | `Right -> `X, -1.
    | `Top -> `Y, 1.
    | `Bottom -> `Y, -1.
  in
  let is_open =
    [%client
      (fun () -> Manip.Class.contain ~%bckgrnd "ot-dr-open" : unit -> bool)]
  in
  (* The distance from the closed position to the open one *)
  let distance =
    [%client
      ( fun () ->
          let d = To_dom.of_element ~%d in
          ~%sign
          *. float
               ( match ~%axis with
               | `X -> d##.offsetWidth
               | `Y -> d##.offsetHeight
               )
        : unit -> float
      )]
  in
  let mobile =
    [%client
      ( Swipe.create (To_dom.of_element ~%d) ~transform:(fun offset ->
            let resting = if ~%is_open () then ~%distance () else 0. in
            Swipe.translate ~%axis (resting +. offset)
        )
        : Swipe.t
      )]
  in
  (* The speed of the drawer when a finger releases it *)
  let velocity = [%client (ref 0. : float ref)] in
  let move =
    [%client
      ( fun ~by ~onend f ->
          Swipe.move ~duration:~%transition_duration ~velocity:!(~%velocity) ~by
            ~%mobile f ~onend:(fun () ->
              Manip.Class.remove ~%bckgrnd "ot-swiping";
              onend ()
          )
        : by:float -> onend:(unit -> unit) -> (unit -> unit) -> unit
      )]
  in
  let reset_scroll_pos =
    [%client
      ( fun () ->
          Dom_html.document##.body##.style##.top := Js.string "";
          Dom_html.window##scrollTo (Js.float 0.) (Js.float !(~%scroll_pos))
        : unit -> unit
      )]
  in
  let stop_open_event =
    [%client
      (React.E.create () : unit React.E.t * (?step:React.step -> unit -> unit))]
  in
  let stop_open =
    [%client (snd ~%stop_open_event : ?step:React.step -> unit -> unit)]
  in
  let close =
    [%client
      ( fun () ->
          if ~%is_open ()
          then (
            ~%stop_open ();
            ~%move
              ~by:(-. ~%distance ())
              ~onend:(fun () ->
                remove_class ~%bckgrnd "closing";
                Option.iter (fun f -> f ()) ~%onclose
              )
              (fun () ->
                remove_class ~%bckgrnd "open";
                remove_class ~%bckgrnd "opening";
                ~%reset_scroll_pos ();
                add_class ~%bckgrnd "closing"
              )
          )
        : unit -> unit
      )]
  in
  let close = wrap_close close in
  (* What an open drawer needs outside of its elements *)
  let set_open =
    [%client
      ( fun () ->
          ~%scroll_pos := Js.to_float Dom_html.window##.scrollY;
          Dom_html.document##.body##.style##.top
          := Js.string (Printf.sprintf "%.2fpx" (-. !(~%scroll_pos)));
          bind_click_outside ~%bckgrnd ~%d ~%close;
          Eliom.Client.Page_status.onactive ~stop:(fst ~%stop_open_event)
            (fun () -> html_ManipClass_add "ot-drawer-open"
          )
        : unit -> unit
      )]
  in
  if opened
  then
    ignore
      [%client
        ( Eliom.Client.Page_status.onactive ~once:true (fun () ->
              if ~%is_open () then ~%set_open ()
          )
          : unit
        )];
  let open_ =
    [%client
      ( fun () ->
          Option.iter (fun f -> f ()) ~%onopen;
          let was_open = ~%is_open () in
          if not was_open then ~%set_open ();
          ~%move
            ~by:(if was_open then 0. else ~%distance ())
            ~onend:(fun () -> remove_class ~%bckgrnd "opening")
            (fun () ->
              add_class ~%bckgrnd "open";
              remove_class ~%bckgrnd "closing";
              add_class ~%bckgrnd "opening"
            )
        : unit -> unit
      )]
  in
  let open_ = wrap_open open_ in
  let _ =
    [%client
      ( Eliom.Client.Page_status.oninactive (fun () ->
            ~%reset_scroll_pos ();
            html_ManipClass_remove "ot-drawer-opening";
            html_ManipClass_remove "ot-drawer-open";
            html_ManipClass_remove "ot-drawer-closing"
        );
        Lwt.return_unit
        : unit Lwt.t
      )]
  in
  let _ =
    [%client
      ( let toggle () = if ~%is_open () then ~%close () else ~%open_ () in
        Lwt_js_events.async (fun () ->
            Lwt_js_events.clicks (To_dom.of_element ~%toggle_button)
              (fun ev _ ->
                Dom.preventDefault ev;
                Dom_html.stopPropagation ev;
                toggle ();
                Lwt.return_unit
            )
        )
        : unit
      )]
  in
  if swipe
  then
    ignore
      [%client
        ( let stay_open () =
            ~%move ~by:0.
              ~onend:(fun () -> remove_class ~%bckgrnd "opening")
              ignore
          in
          Swipe.gesture ~axis:~%axis ~enabled:~%is_open
            ~range:(fun () ->
              let distance = ~%distance () in
              min 0. (-.distance), max 0. (-.distance)
            )
            ~onstart:(fun () -> Manip.Class.add ~%bckgrnd "ot-swiping")
            ~onend:(fun ~velocity offset ->
              ~%velocity := velocity;
              let distance = ~%distance () in
              if (offset +. (projection *. velocity)) /. -.distance > 0.3
              then ~%close ();
              (* [wrap_close] can prevent the drawer from closing *)
              if ~%is_open () then stay_open ();
              ~%velocity := 0.
            )
            ~oncancel:(fun _ -> stay_open ())
            (To_dom.of_element ~%bckgrnd)
            ~%mobile
          : unit
        )];
  bckgrnd, open_, close
