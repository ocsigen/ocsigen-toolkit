(** Swiping an element *)

[%%shared open Js_of_ocaml]
[%%client open Js_of_ocaml_lwt]

open%client Eliom.Content.Html
open%client Lwt.Syntax

[%%shared open Eliom.Content.Html.F]

(** sensibility for detecting swipe left/right or up/down *)

let%client threshold = 0.
let%client px_of_int v = Js.string (string_of_int v ^ "px")

let%client identifier ev =
  Js.Optdef.case
    ev##.changedTouches##(item 0)
    (fun () -> 0)
    (fun a -> a##.identifier)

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

let%client add_transition transition_duration =
  let s = Js.string (Printf.sprintf "%.2fs" transition_duration) in
  fun elt -> elt##.style##.transitionDuration := s

let%client remove_transition elt =
  elt##.style##.transitionDuration := Js.string "0s"

type%client status = Stopped | Start | Below | Above | Aborted | In_progress

let%client dispatch_event ~ev elt name x y =
  Js.Opt.iter elt##.parentNode (fun target ->
      let event =
        try
          (* Better version, but unsupported on iOS and Android: *)
          let touchevent = Js.Unsafe.global##.TouchEvent in
          let touch = Js.Unsafe.global##.Touch in
          let touch =
            new%js touch
              object%js
                val identifier = identifier ev
                val target = target
                val clientX = Js.float x
                val clientY = Js.float y
              end
          in
          if not (Js.Opt.test touch##.target)
          then failwith "new Touch() not supported";
          let opt =
            object%js
              val bubbles = Js._true
              val changedTouches = Js.array [|touch|]
            end
          in
          new%js touchevent (Js.string name) opt
        with e ->
          Printf.eprintf "%s\n"
            ("exn: " ^ Printexc.to_string e ^ " - switching to workaround. ");
          (* HACK *)
          let customEvent = Js.Unsafe.global##.CustomEvent in
          let opt =
            object%js
              val bubbles = Js._true
            end
          in
          let event = new%js customEvent (Js.string name) opt in
          let touch =
            object%js
              val identifier = identifier ev
              val target = target
              val clientX = Js.float x
              val clientY = Js.float y
            end
          in
          let touches =
            object%js
              val item = Js.wrap_callback (fun _ -> Js.def touch)
            end
          in
          (Js.Unsafe.coerce event)##.changedTouches := touches;
          (* END HACK *)
          event
      in
      (Js.Unsafe.coerce target)##dispatchEvent event
  )

let%shared bind
    ?(transition_duration = 0.3)
    ?(min : (unit -> int) Eliom.Client_value.t option)
    ?(max : (unit -> int) Eliom.Client_value.t option)
    ~(compute_final_pos :
       (Dom_html.touchEvent Js.t -> int -> int) Eliom.Client_value.t
       )
    ?(onstart :
       (Dom_html.touchEvent Js.t -> int -> unit) Eliom.Client_value.t option
       )
    ?(onmove :
       (Dom_html.touchEvent Js.t -> int -> unit) Eliom.Client_value.t option
       )
    ?(onend :
       (Dom_html.touchEvent Js.t -> int -> unit) Eliom.Client_value.t option
       )
    (elt : Html_types.div_content elt) =
  ignore
    [%client
      ( let elt = (~%elt :> Html_types.div_content elt) in
        let elt' = To_dom.of_element elt in
        let startx = ref 0. (* position when touch starts *) in
        let starty = ref 0. (* position when touch starts *) in
        let status = ref Stopped in
        (* Set if the current touch moved the element *)
        let position = ref None in
        let moves = Lib.moves ~property:"left" elt' in
        let onpanend ev _ =
          status := Stopped;
          Option.iter
            (fun pos ->
              position := None;
              add_transition ~%transition_duration elt';
              let left = ~%compute_final_pos ev pos in
              elt'##.style##.left := px_of_int left;
              Option.iter (fun f -> f ev left) ~%onend;
              Lib.at_move_end (Lib.new_move moves) (fun () ->
                  Manip.Class.remove elt "ot-swiping"
              )
            )
            !position;
          Lwt.return_unit
        in
        let onpanstart0 () = status := Start in
        let onpanstart ev _ =
          startx := clX ev -. float elt'##.offsetLeft;
          starty := clY ev;
          onpanstart0 ();
          Lwt.return_unit
        in
        let onpan ev _ =
          let left = clX ev -. !startx in
          let pos = Float.(to_int (round left)) in
          let do_pan pos =
            position := Some pos;
            elt'##.style##.left := px_of_int pos
          in
          if !status = Start
          then
            status :=
              if abs_float (clY ev -. !starty) >= abs_float left
              then Aborted (* vertical scrolling *)
              else if abs_float left > threshold
              then (
                (* We decide to take the event *)
                Lib.interrupt_move moves;
                Manip.Class.add elt "ot-swiping";
                remove_transition elt';
                Option.iter (fun f -> f ev pos) ~%onstart;
                (* We send a touchcancel to the parent (who received the start) *)
                dispatch_event ~ev elt' "touchcancel" (clX ev) (clY ev);
                In_progress
              )
              else !status;
          let min = Option.map (fun f -> f ()) ~%min in
          let max = Option.map (fun f -> f ()) ~%max in
          if !status = In_progress
          then (
            match min, max with
            | Some min, _ when left < float min ->
                (* min reached.
                    We stop the movement of this element
                    and dispatch it to the parent. *)
                status := Below;
                Option.iter (fun f -> f ev min) ~%onmove;
                do_pan min;
                (* We send a touchstart event to the parent *)
                dispatch_event ~ev elt' "touchstart"
                  (float min +. !startx)
                  (clY ev);
                (* We propagate *)
                Lwt.return_unit
            | _, Some max when left > float max ->
                (* max reached.
                    We stop the movement of this element
                    and dispatch it to the parent. *)
                status := Above;
                Option.iter (fun f -> f ev max) ~%onmove;
                do_pan max;
                (* We send a touchstart event to the parent *)
                dispatch_event ~ev elt' "touchstart"
                  (float max +. !startx)
                  (clY ev);
                (* We propagate *)
                Lwt.return_unit
            | _ ->
                Dom_html.stopPropagation ev;
                Dom.preventDefault ev;
                Option.iter (fun f -> f ev pos) ~%onmove;
                do_pan pos;
                Lwt.return_unit
          )
          else
            (* Shall we restart swiping this element? *)
            let restart_pos =
              match !status, min, max with
              | Below, Some min, _ when left >= float min -> Some min
              | Above, _, Some max when left <= float max -> Some max
              | _ -> None
            in
            match restart_pos with
            | Some restart_pos ->
                (* We restart the movement of this element *)
                (* We send a touchmove event to the parent to fix
                    its position precisely,
                    but no touchend because it would possibly trigger a transition. *)
                dispatch_event ~ev elt' "touchmove"
                  (float restart_pos +. !startx)
                  (clY ev);
                onpanstart0 ( (* restart_pos + !startx *) );
                Dom_html.stopPropagation ev;
                do_pan pos;
                Lwt.return_unit
            | None -> (* We propagate *) Lwt.return_unit
        in
        Lwt.async (fun () -> Lwt_js_events.touchstarts elt' onpanstart);
        Lwt.async (fun () -> Lwt_js_events.touchmoves elt' onpan);
        Lwt.async (fun () -> Lwt_js_events.touchends elt' onpanend);
        Lwt.async (fun () -> Lwt_js_events.touchcancels elt' onpanend)
        : unit
      )]
