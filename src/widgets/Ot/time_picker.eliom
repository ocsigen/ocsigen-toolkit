(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2015
 * Vasilis Papavasileiou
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

[%%shared.start] (* shared by default, override as necessary *)

open Eliom.Shared.React.S.Infix
open Eliom.Content.Html
open%client Js_of_ocaml

type step = Hours | Minutes

(* Times *)

let round_time ~round_5 (h, m) =
  if round_5
  then
    let last = (23 * 60) + 55 in
    let t = min last (((h * 60) + m + 2) / 5 * 5) in
    t / 60, t mod 60
  else h, m

let move_time ~round_5 step delta (h, m) =
  let add n delta = (n + delta + 60) mod 60 in
  match step with
  | Hours -> (h + delta + 24) mod 24, m
  | Minutes -> h, add m (if round_5 then 5 * delta else delta)

let string_of_hours ~h24 h =
  if h24
  then Printf.sprintf "%02d" h
  else string_of_int (if h mod 12 = 0 then 12 else h mod 12)

let string_of_time ~h24 (h, m) =
  Printf.sprintf "%s:%02d%s" (string_of_hours ~h24 h) m
    (if h24 then "" else if h < 12 then " AM" else " PM")

(* Geometry of the dial. Its values are evenly spaced on one or two rings. The
   unit is 1% of its width, the origin is its center, y goes down, and the
   angles are in degrees, clockwise from the top. *)

let half_width = 50.
let outer_ring = 40.
let inner_ring = 25.
let handle_radius = 9.

(* Nearer to the center, the direction of a finger is not significant *)
let dead_zone = 6.

let nearest_value ~count angle =
  Float.to_int (Float.round (angle *. float_of_int count /. 360.)) mod count

let time_at ~h24 ~minute_step step (h, m) (x, y) =
  let radius = Float.hypot x y in
  if radius < dead_zone
  then None
  else
    let angle = Float.atan2 x (-.y) *. 180. /. Float.pi in
    let angle = if angle < 0. then angle +. 360. else angle in
    Some
      ( match step with
      | Hours ->
          let afternoon =
            if h24 then radius > (inner_ring +. outer_ring) /. 2. else h >= 12
          in
          let h = nearest_value ~count:12 angle in
          (if afternoon then h + 12 else h), m
      | Minutes ->
          h, minute_step * nearest_value ~count:(60 / minute_step) angle
      )

let position_of ~h24 step (h, m) =
  let radius, angle =
    match step with
    | Hours ->
        ( (if h24 && h < 12 then inner_ring else outer_ring)
        , float_of_int (h mod 12) *. 30. )
    | Minutes -> outer_ring, float_of_int m *. 6.
  in
  let angle = angle *. Float.pi /. 180. in
  radius *. sin angle, -.radius *. cos angle

(* The dial *)

let length x = x, Some `Px

(* A gesture in progress: the step and the time at its beginning, and the time
   under the pointer. It is out of date if the program changes one of the first
   two. *)
let time_shown step time = function
  | Some (step', time', under_pointer) when step' = step && time' = time ->
      under_pointer
  | _ -> time

let label ~h24 step (h, m) =
  match step with
  | Hours when h24 -> if h = 0 then "00" else string_of_int h
  | Hours -> string_of_hours ~h24 h
  | Minutes -> Printf.sprintf "%02d" m

(* Is there a number of the dial for this time? *)
let on_number step (_, m) =
  match step with Hours -> true | Minutes -> m mod 5 = 0

(* Two pickers of a page must not have the same identifiers, even if one comes
   from the server. With Eliom 13.0, [make_cryptographic_safe_string] raises an
   exception on the client. *)
let%server new_id () = "ot-tp-" ^ Eliom.Lib.make_cryptographic_safe_string ()
let%client new_id () = Lib.new_id "ot-tp"

(* The dial of [step], hidden during the other step. Both are always in the
   page, and made of F nodes: Eliom does not send SVG elements as SVG if they are
   not in the page. There is no reactive text either: on the server, it
   is a <span>. *)
let dial_svg ~h24 step ~current ~shown =
  let position = shown >|= [%shared position_of ~h24:~%h24 ~%step] in
  let x = position >|= [%shared fun (x, _) -> length x]
  and y = position >|= [%shared fun (_, y) -> length y]
  and hand =
    position >|= [%shared fun (x, y) -> Printf.sprintf "M 0 0 L %.2f %.2f" x y]
  and dot =
    shown
    >|= [%shared fun time -> length (if on_number ~%step time then 0. else 0.8)]
  and times =
    match step with
    | Hours -> List.init (if h24 then 24 else 12) (fun h -> h, 0)
    | Minutes -> List.init 12 (fun i -> 0, 5 * i)
  and classes =
    match step with
    | Hours when h24 -> ["ot-tp-clock"; "ot-tp-clock-hr"; "ot-tp-clock-24h"]
    | Hours -> ["ot-tp-clock"; "ot-tp-clock-hr"]
    | Minutes -> ["ot-tp-clock"; "ot-tp-clock-min"]
  in
  let open Eliom.Content.Svg in
  let numbers classes =
    List.map
      (fun time ->
        let x, y = position_of ~h24 step time in
        F.text
          ~a:
            [ F.a_class ("ot-tp-text" :: classes)
            ; F.a_dominant_baseline `Central
            ; F.a_text_anchor `Middle
            ; F.a_x_list [length x]
            ; F.a_y_list [length y]
            ]
          [F.txt (label ~h24 step time)]
      )
      times
  in
  let handle attributes =
    F.circle
      ~a:(F.a_r (length handle_radius) :: R.a_cx x :: R.a_cy y :: attributes)
      []
  and handle_id = new_id () in
  let hidden =
    (* On the server, ~%step is the variable step: do not hide it *)
    current
    >|= [%shared
          fun current -> if current = ~%step then "" else "display: none"]
  in
  Eliom.Content.Html.F.svg
    ~a:
      [ F.a_class classes
      ; R.a_style hidden
      ; F.a_viewBox
          (-.half_width, -.half_width, 2. *. half_width, 2. *. half_width)
      ]
    [ F.clipPath ~a:[F.a_id handle_id] [handle []]
    ; F.circle
        ~a:
          [ F.a_class ["ot-tp-center"]
          ; F.a_r (length 1.6)
          ; F.a_cx (length 0.)
          ; F.a_cy (length 0.)
          ]
        []
    ; F.path ~a:[F.a_class ["ot-tp-hand"]; R.a_d hand] []
    ; F.g (numbers [])
    ; handle [F.a_class ["ot-tp-hand-circle"]]
    ; F.circle
        ~a:[F.a_class ["ot-tp-hand-dot"]; R.a_r dot; R.a_cx x; R.a_cy y]
        []
    ; (* The part of the numbers that is over the handle has another color *)
      F.g
        ~a:[F.a_clip_path (Printf.sprintf "url(#%s)" handle_id)]
        (numbers ["ot-tp-selected"])
    ]

(* Gestures and keys *)

let%client vibrate () =
  (* Not in js_of_ocaml. Safari and Firefox do not have it. *)
  let navigator = Dom_html.window##.navigator in
  if Js.Optdef.test (Js.Unsafe.get navigator (Js.string "vibrate"))
  then
    ignore
      ( Js.Unsafe.meth_call navigator "vibrate" [|Js.Unsafe.inject 10|]
        : bool Js.t
      )

type%client gesture =
  {pointer : int; step : step; time : int * int  (** At the beginning *)}

(* [set_preview] is called during the gesture, [choose] at its end *)
let%client bind_pointer
    ~h24
    ~round_5
    ~vibrate:with_vibration
    ~step
    ~time
    ~preview
    ~set_preview
    ~choose
    elt =
  let gesture = ref None in
  let on event f =
    ignore
      ( Dom_html.addEventListener elt event
          (Dom_html.handler (fun ev -> f ev; Js._true))
          Js._false
        : Dom_html.event_listener_id
      )
  in
  let is_touch ev = Js.to_string ev##.pointerType = "touch" in
  let stop () =
    gesture := None;
    set_preview None
  in
  let captured g = Js.to_bool (elt##hasPointerCapture g.pointer) in
  (* The gesture stops if the program changes the step or the time, or removes the
     clock from the page (the capture is lost) *)
  let on_current event f =
    on event (fun ev ->
        match !gesture with
        | Some g when g.pointer = ev##.pointerId ->
            if
              captured g
              && g.step = React.S.value step
              && g.time = React.S.value time
            then f ev g
            else stop ()
        | _ -> ()
    )
  in
  let show ev g =
    let clock =
      match g.step with
      | Hours -> ".ot-tp-clock-hr"
      | Minutes -> ".ot-tp-clock-min"
    in
    Js.Opt.iter (elt##querySelector (Js.string clock)) @@ fun clock ->
    let r = clock##getBoundingClientRect in
    let hidden = Js.to_float r##.right <= Js.to_float r##.left in
    let coord v first last =
      let v = Js.to_float v in
      let first = Js.to_float first and last = Js.to_float last in
      ((v -. first) /. (last -. first) *. 2. *. half_width) -. half_width
    in
    let previous = React.S.value preview in
    let minute_step = if round_5 then 5 else 1 in
    let under_pointer =
      time_at ~h24 ~minute_step g.step
        (time_shown g.step g.time previous)
        ( coord ev##.clientX r##.left r##.right
        , coord ev##.clientY r##.top r##.bottom
        )
    in
    match under_pointer with
    | Some t when (not hidden) && previous <> Some (g.step, g.time, t) ->
        set_preview (Some (g.step, g.time, t));
        if with_vibration && is_touch ev then vibrate ()
    | _ -> ()
  in
  on Dom_html.Event.pointerdown (fun ev ->
      Dom_html.stopPropagation ev;
      let free =
        match !gesture with None -> true | Some g -> not (captured g)
      in
      if free && ev##.button = 0 && not (Js.to_bool ev##.ctrlKey)
      then (
        let g =
          { pointer = ev##.pointerId
          ; step = React.S.value step
          ; time = React.S.value time
          }
        in
        stop ();
        gesture := Some g;
        elt##setPointerCapture g.pointer;
        show ev g
      )
  );
  on_current Dom_html.Event.pointermove show;
  on_current Dom_html.Event.pointerup (fun _ g ->
      let chosen = React.S.value preview in
      stop ();
      Option.iter (fun (_, _, t) -> choose g.step t) chosen
  );
  on_current Dom_html.Event.pointercancel (fun _ _ -> stop ());
  (* The widgets around the clock (Swipe, Pulltorefresh...) must not follow the
     finger *)
  let on_touch event f =
    ignore
      ( Dom_html.addEventListenerWithOptions elt event ~passive:Js._false
          (Dom_html.handler (fun ev ->
               Dom_html.stopPropagation ev;
               f ev;
               Js._true
           )
          )
        : Dom_html.event_listener_id
      )
  in
  on_touch Dom_html.Event.touchstart ignore;
  on_touch Dom_html.Event.touchmove ignore;
  on_touch Dom_html.Event.touchcancel ignore;
  (* No click after a tap: if [choose] closes a popup, the click would be for the
     element behind it *)
  on_touch Dom_html.Event.touchend (fun ev ->
      if Js.to_bool ev##.cancelable then Dom.preventDefault ev
  )

let%client bind_keys ~move ~validate elt =
  let handler ev =
    let action =
      let open Dom_html.Keyboard_code in
      match of_event ev with
      | ArrowUp | ArrowRight -> Some (fun () -> move 1)
      | ArrowDown | ArrowLeft -> Some (fun () -> move (-1))
      | (Enter | NumpadEnter) when not (Js.to_bool ev##.repeat) -> Some validate
      | _ -> None
    in
    match action with
    | Some f
      when not
             (Js.to_bool ev##.altKey
             || Js.to_bool ev##.ctrlKey
             || Js.to_bool ev##.metaKey
             ) ->
        f (); Js._false
    | _ -> Js._true
  in
  ignore
    ( Dom_html.addEventListener elt Dom_html.Event.keydown
        (Dom_html.handler handler) Js._false
      : Dom_html.event_listener_id
    )

(* The widget *)

let am_pm time set_time =
  let button label side ~afternoon =
    let active = time >|= [%shared fun (h, _) -> h >= 12 = ~%afternoon] in
    D.button
      ~a:
        [ F.a_button_type `Button
        ; R.a_class
            (active
            >|= [%shared
                  fun active ->
                    [(if active then "ot-active" else "ot-inactive"); ~%side]]
            )
        ; R.a_aria "pressed"
            (active >|= [%shared fun active -> [string_of_bool active]])
        ; F.a_onclick
            [%client
              fun _ ->
                let h, m = React.S.value ~%time in
                ~%set_time (((h mod 12) + if ~%afternoon then 12 else 0), m)]
        ]
      [F.txt label]
  in
  D.div
    ~a:[F.a_class ["ot-toggle"]]
    [button "AM" "ot-up" ~afternoon:false; button "PM" "ot-down" ~afternoon:true]

let tile ~name ~label ~text this_step step set_step =
  D.button
    ~a:
      [ F.a_button_type `Button
      ; F.a_title label
      ; R.a_class
          (step
          >|= [%shared
                fun step ->
                  [ ~%name
                  ; ( if step = ~%this_step
                      then "ot-tp-active"
                      else "ot-tp-inactive"
                    )
                  ]]
          )
      ; R.a_aria "pressed"
          (step >|= [%shared fun step -> [string_of_bool (step = ~%this_step)]])
      ; F.a_onclick [%client fun _ -> ~%set_step ~%this_step]
      ]
    [R.txt text]

let make
    ?(action : (int * int -> unit Lwt.t) Eliom.Client_value.t option)
    ?(init = 0, 0)
    ?(update : (int * int) React.E.t Eliom.Client_value.t option)
    ?(round_5 = false)
    ?(h24 = true)
    ?(vibrate = true)
    ?(labels = "Hours", "Minutes")
    () =
  let hours_label, minutes_label = labels in
  let step, set_step = Eliom.Shared.React.S.create Hours
  and time, set_time = Eliom.Shared.React.S.create (round_time ~round_5 init)
  and preview, set_preview = Eliom.Shared.React.S.create None in
  let shown = Eliom.Shared.React.S.l3 [%shared time_shown] step time preview in
  let dial step' = dial_svg ~h24 step' ~current:step ~shown in
  let dial =
    D.div
      ~a:
        [ F.a_class ["ot-tp-dial"]
        ; F.a_style "touch-action: none"
        ; F.a_tabindex 0
        ; F.a_role ["slider"]
        ; R.a_aria "label"
            (step
            >|= [%shared
                  function
                  | Hours -> [~%hours_label]
                  | Minutes -> [~%minutes_label]]
            )
        ; F.a_aria "valuemin" ["0"]
        ; R.a_aria "valuemax"
            (step >|= [%shared function Hours -> ["23"] | Minutes -> ["59"]])
        ; R.a_aria "valuenow"
            (Eliom.Shared.React.S.l2
               [%shared
                 fun step (h, m) ->
                   [string_of_int (match step with Hours -> h | Minutes -> m)]]
               step shown
            )
        ; R.a_aria "valuetext"
            (shown >|= [%shared fun t -> [string_of_time ~h24:~%h24 t]])
        ]
      [dial Hours; dial Minutes]
  in
  let display =
    D.div
      ~a:[F.a_class ["ot-tp-display"]; F.a_dir `Ltr]
      [ tile ~name:"ot-tp-hours" ~label:hours_label
          ~text:(shown >|= [%shared fun (h, _) -> string_of_hours ~h24:~%h24 h])
          Hours step set_step
      ; F.span ~a:[F.a_class ["ot-tp-separator"]] [F.txt ":"]
      ; tile ~name:"ot-tp-minutes" ~label:minutes_label
          ~text:(shown >|= [%shared fun (_, m) -> Printf.sprintf "%02d" m])
          Minutes step set_step
      ]
  in
  let header =
    F.div
      ~a:[F.a_class ["ot-tp-header"]]
      (if h24 then [display] else [display; am_pm time set_time])
  in
  let container = D.div ~a:[F.a_class ["ot-tp-container"]] [header; dial] in
  ignore
    [%client
      ( let elt = To_dom.of_element ~%dial in
        let validate step time =
          match step with
          | Hours -> ~%set_step Minutes
          | Minutes ->
              Option.iter (fun f -> Lwt.async (fun () -> f time)) ~%action
        in
        bind_pointer elt ~h24:~%h24 ~round_5:~%round_5 ~vibrate:~%vibrate
          ~step:~%step ~time:~%time ~preview:~%preview
          ~set_preview:(fun p -> ~%set_preview p)
          ~choose:(fun step time -> ~%set_time time; validate step time);
        bind_keys elt
          ~move:(fun delta ->
            ~%set_time
              (move_time ~round_5:~%round_5 (React.S.value ~%step) delta
                 (React.S.value ~%time)
              )
          )
          ~validate:(fun () ->
            validate (React.S.value ~%step) (React.S.value ~%time)
          )
        : unit
      )];
  Option.iter
    (fun update ->
      ignore
        [%client
          ( Eliom.Lib.Dom_reference.retain
              (To_dom.of_element ~%container)
              ~keep:
                (React.E.map
                   (fun t -> ~%set_time (round_time ~round_5:~%round_5 t))
                   ~%update
                )
            : unit
          )]
    )
    update;
  container, time, [%client (fun () -> ~%set_step Hours : unit -> unit)]

let make_hours_minutes_seq ?action ?init ?update ?round_5 ?h24 () =
  make ?action ?init ?update ?round_5 ?h24 ()
