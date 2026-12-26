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

type%client status = Stopped | Start | Aborted | In_progress

let%client clX ev =
  Js.Optdef.case
    ev##.changedTouches##(item 0)
    (fun () -> 0.)
    (fun a -> Js.to_float a##.clientX)

let%client clY ev =
  Js.Optdef.case
    ev##.changedTouches##(item 0)
    (fun () -> 0.)
    (fun a -> Js.to_float a##.clientY)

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

(* Returns [(drawer, open_drawer, close_drawer)]
 * [ drawer ] DOM element
 * [ open_drawer ] function to open the drawer
 * [ close_drawer ] function to close the drawer *)
let%shared drawer
    ?(a = [])
    ?(position = `Left)
    ?(opened = false)
    ?(swipe = true)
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
  let bind_touch :
      ((unit -> unit) Lwt.t * (unit -> unit) Lwt.u) Eliom.Client_value.t =
    [%client Lwt.wait ()]
  in
  let touch_thread = [%client (ref Lwt.return_unit : unit Lwt.t ref)] in
  let abort_swipe = [%client (ref (fun () -> ()) : (unit -> unit) ref)] in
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
  (* [after_move f] calls [f] at the end of the move just started, unless the
     drawer is opened or closed again before *)
  let after_move =
    [%client
      ( let moves = Lib.moves ~property:"transform" (To_dom.of_element ~%d) in
        fun f -> Lib.at_move_end (Lib.new_move moves) f
        : (unit -> unit) -> unit
      )]
  in
  let close =
    [%client
      ( fun () ->
          if Manip.Class.contain ~%bckgrnd "ot-dr-open"
          then (
            ~%stop_open ();
            !(~%abort_swipe) ();
            remove_class ~%bckgrnd "open";
            remove_class ~%bckgrnd "opening";
            ~%reset_scroll_pos ();
            add_class ~%bckgrnd "closing";
            Lwt.cancel !(~%touch_thread);
            ~%after_move (fun () ->
                remove_class ~%bckgrnd "closing";
                Option.iter (fun f -> f ()) ~%onclose
            )
          )
        : unit -> unit
      )]
  in
  let close = wrap_close close in
  let open_ =
    [%client
      ( fun () ->
          ~%scroll_pos := Js.to_float Dom_html.window##.scrollY;
          add_class ~%bckgrnd "open";
          Option.iter (fun f -> f ()) ~%onopen;
          Dom_html.document##.body##.style##.top
          := Js.string (Printf.sprintf "%.2fpx" (-. !(~%scroll_pos)));
          remove_class ~%bckgrnd "closing";
          add_class ~%bckgrnd "opening";
          Lwt.cancel !(~%touch_thread);
          Lwt.async (fun () ->
              let* bind_touch = fst ~%bind_touch in
              bind_touch (); Lwt.return_unit
          );
          bind_click_outside ~%bckgrnd ~%d ~%close;
          Eliom.Client.Page_status.onactive ~stop:(fst ~%stop_open_event)
            (fun () -> html_ManipClass_add "ot-drawer-open"
          );
          ~%after_move (fun () -> remove_class ~%bckgrnd "opening")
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
      ( let toggle () =
          if Manip.Class.contain ~%bckgrnd "ot-dr-open"
          then ~%close ()
          else ~%open_ ()
        in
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
  let _ =
    if swipe
    then
      [%client
        ( (* Swipe to close: *)
          let dr = To_dom.of_element ~%d in
          let bckgrnd' = To_dom.of_element ~%bckgrnd in
          let cl = ~%close in
          let animation_frame_requested = ref false in
          let action = ref (`Move 0.) in
          let status = ref Stopped in
          let set_transform s =
            let s = Js.string s in
            dr##.style##.transform := s;
            (Js.Unsafe.coerce dr##.style)##.webkitTransform := s
          in
          let swipes = Lib.moves ~property:"transform" dr in
          let end_swipe () =
            Lib.at_move_end (Lib.new_move swipes) (fun () ->
                dr##.style##.transition := Js.string "";
                Manip.Class.remove ~%bckgrnd "ot-swiping"
            )
          in
          (* When the program closes the drawer during a swipe *)
          (~%abort_swipe :=
             fun () ->
               if !status <> Stopped || !animation_frame_requested
               then (
                 status := Aborted;
                 (* Replaces the move that may be waiting for the next frame *)
                 action := `Open;
                 dr##.style##.transition := Js.string "";
                 set_transform "";
                 Manip.Class.remove ~%bckgrnd "ot-swiping"
               )
          );
          let perform_animation a =
            if !action = `Close && a = `Open
            then
              (* We received a panend after a swipeleft. We ignore it. *)
              Lwt.return_unit
            else (
              action := a;
              if not !animation_frame_requested
              then (
                animation_frame_requested := true;
                let* () = Lwt_js_events.request_animation_frame () in
                animation_frame_requested := false;
                ( match !action with
                | `Move delta ->
                    ( match ~%position with
                      | `Top -> "translateY(calc(100% + "
                      | `Right -> "translateX(calc(-100% + "
                      | `Bottom -> "translateY(calc(-100% + "
                      | `Left -> "translateX(calc(100% + "
                      )
                    |> (fun t -> Printf.sprintf "%s%.2fpx))" t delta)
                    |> set_transform
                | `Close -> set_transform ""; cl (); end_swipe ()
                | `Open -> set_transform ""; end_swipe ()
                );
                Lwt.return_unit
              )
              else Lwt.return_unit
            )
          in
          (* let hammer = Hammer.make_hammer bckgrnd in *)
          let startx = ref 0. (* position when touch starts *) in
          let starty = ref 0. (* position when touch starts *) in
          let onpan ev _ =
            let left = clX ev -. !startx in
            let top = clY ev -. !starty in
            if !status = Start
            then
              status :=
                if
                  (~%position = `Top || ~%position = `Bottom)
                  && abs_float left > abs_float top
                  || (~%position = `Left || ~%position = `Right)
                     && abs_float top > abs_float left
                then Aborted (* Orthogonal scrolling *)
                else if
                  (~%position = `Top || ~%position = `Bottom)
                  && abs_float top <= Swipe.threshold
                  || (~%position = `Left || ~%position = `Right)
                     && abs_float left <= Swipe.threshold
                then !status
                else (
                  (* We decide to take the event *)
                  Lib.interrupt_move swipes;
                  Manip.Class.add ~%bckgrnd "ot-swiping";
                  dr##.style##.transition
                  := Js.string "-webkit-transform 0s, transform 0s";
                  In_progress
                );
            if !status = In_progress
            then (
              Dom.preventDefault ev;
              Dom_html.stopPropagation ev;
              (* If the finger goes back past its start point, the drawer stays
                 open *)
              let move =
                match ~%position with
                | `Top -> min top 0.
                | `Right -> max left 0.
                | `Bottom -> max top 0.
                | `Left -> min left 0.
              in
              perform_animation (`Move move)
            )
            else Lwt.return_unit
          in
          let onpanend ev _ =
            if !status = In_progress
            then (
              status := Stopped;
              dr##.style##.transition
              := Js.string "-webkit-transform .35s, transform .35s";
              let deltaX = clX ev -. !startx in
              let deltaY = clY ev -. !starty in
              (* Towards the closed position *)
              let distance, size =
                match ~%position with
                | `Top -> -.deltaY, dr##.offsetHeight
                | `Right -> deltaX, dr##.offsetWidth
                | `Bottom -> deltaY, dr##.offsetHeight
                | `Left -> -.deltaX, dr##.offsetWidth
              in
              if distance > 0.3 *. float size
              then perform_animation `Close
              else perform_animation `Open
            )
            else (
              status := Stopped;
              Lwt.return_unit
            )
          in
          let onpanstart ev _ =
            status := Start;
            startx := clX ev;
            starty := clY ev;
            let* () = onpan ev a in
            let following = Lwt_js_events.touchmoves bckgrnd' onpan in
            let* ev =
              Lwt.pick
                [ Lwt_js_events.touchend bckgrnd'
                ; Lwt_js_events.touchcancel bckgrnd'
                ]
            in
            (* Another finger can still be on the drawer *)
            Lwt.cancel following; onpanend ev ()
          in
          Lwt.wakeup (snd ~%bind_touch) (fun () ->
              let t = Lwt_js_events.touchstarts bckgrnd' onpanstart in
              ~%touch_thread := t
          )
          (* Hammer.bind_callback hammer "panstart" onpanstart; *)
          (* Hammer.bind_callback hammer "panmove" onpan; *)
          (* Hammer.bind_callback hammer "panend" onpanend; *)
          (* Hammer.bind_callback hammer *)
          (*   (if ~%position = `Left then "swipeleft" else "swiperight") *)
          (*   (fun _ -> Lwt.async (fun () -> perform_animation `Close)) *)
          : unit
        )]
    else [%client ()]
  in
  bckgrnd, open_, close
