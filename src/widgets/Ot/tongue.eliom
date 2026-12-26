[%%shared
open Eliom.Content.Html
open Eliom.Content.Html.F]

[%%client
open Lwt.Infix
open Lwt.Syntax
open Js_of_ocaml
open Js_of_ocaml_lwt]

let%client inertia_parameter1 = 0.1

(* WARNING: inertia_parameter1 must be adapted to cubic-bezier in CSS!
   If small (0.1), the elt will slow down very progressively and the movement will
   last for a long time (for a given distance).
   If large (1), the elt will keep its speed during the whole movement
   and stop abruptly.
   If 0.5, the movement will last twice as long
   than if it was keeping its initial speed all along (for the same distance).
   Corresponds to the first argument of cubic-bezier(,,,) if the second one is 1.
   It must be adjusted so that the initial speed of the transition
   matches the current speed when the finger is released.
   dx = average_speed * dt
   dx = initial_speed * dt / inertia_parameter1
*)
let%client inertia_parameter2 = 0.1

(* Controls the movement duration, which depends on initial speed.
   Higher value, longer movement.
*)
let%client inertia_parameter3 = 0.5

(* Controls the movement duration.
   If large (1.0) high duration for high initial speed.
   dt = (inertia_parameter2 * speed)^inertia_parameter3
*)
let%client average_time = 0.1

type%shared simple_stop = [`Percent of int | `Px of int | `Full_content]

type%shared stop =
  [ `Percent of int
  | `Px of int
  | `Full_content
  | `Interval of simple_stop * simple_stop ]

type%shared tongue =
  { elt : Html_types.div Eliom.Content.Html.D.elt
  ; stop_signal_before : simple_stop React.S.t Eliom.Client_value.t
  ; stop_signal_after : simple_stop React.S.t Eliom.Client_value.t
  ; swipe_pos : int React.S.t Eliom.Client_value.t
  ; px_signal_before : int React.S.t Eliom.Client_value.t
  ; px_signal_after : int React.S.t Eliom.Client_value.t
  }

let%client now () = Js.to_float (new%js Js.date_now)##getTime /. 1000.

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

let%client documentsize vert =
  (if vert then snd else fst) (Size.get_document_size ())

let%client pxb v = Printf.sprintf "translateY(%dpx)" (documentsize true - v)
let%client pxr v = Printf.sprintf "translateX(%dpx)" (-v)
let%client pxt v = Printf.sprintf "translateY(%dpx)" v
let%client pxl v = Printf.sprintf "translateX(%dpx)" v

let%client perb v =
  Printf.sprintf "translateY(%dpx)" (documentsize true * (100 - v) / 100)

let%client perr v =
  Printf.sprintf "translateX(%dpx)" (documentsize false * -v / 100)

let%client pert v =
  Printf.sprintf "translateY(%dpx)" (documentsize true * v / 100)

let%client perl v =
  Printf.sprintf "translateX(%dpx)" (documentsize false * v / 100)

let%client full_size tongue_elt vert =
  if vert
  then (To_dom.of_element tongue_elt)##.scrollHeight
  else (To_dom.of_element tongue_elt)##.scrollWidth

let%client make_stop tongue_elt side stop =
  let vert = side = `Top || side = `Bottom in
  Js.string
  @@
  match side, stop with
  | `Bottom, `Px v -> pxb v
  | `Left, `Px v -> pxl v
  | `Top, `Px v -> pxt v
  | `Right, `Px v -> pxr v
  | `Bottom, `Full_content -> pxb @@ full_size tongue_elt vert
  | `Left, `Full_content -> pxl @@ full_size tongue_elt vert
  | `Top, `Full_content -> pxt @@ full_size tongue_elt vert
  | `Right, `Full_content -> pxr @@ full_size tongue_elt vert
  | `Bottom, `Percent v -> perb v
  | `Left, `Percent v -> perl v
  | `Top, `Percent v -> pert v
  | `Right, `Percent v -> perr v

let%shared class_of_side = function
  | `Top -> "ot-tongue-top"
  | `Bottom -> "ot-tongue-bottom"
  | `Left -> "ot-tongue-left"
  | `Right -> "ot-tongue-right"

let%client get_size ~side elt =
  let w, h = Size.get_document_size () in
  match side with
  | `Top -> Size.client_bottom elt
  | `Bottom -> float h -. Size.client_top elt
  | `Left -> Size.client_right elt
  | `Right -> float w -. Size.client_left elt

let%client px_of_simple_stop vert tongue_elt stop =
  let docsize = documentsize vert in
  match stop with
  | `Px v -> v
  | `Percent v -> v * docsize / 100
  | `Full_content -> full_size tongue_elt vert

(** Convert a list of stops in pixels, for current screen size *)
let%client px_of_stops tongue_elt vert stops =
  let docsize = documentsize vert in
  let px_of_simple_stop interval_info stop acc =
    match stop with
    | `Px v as a -> (v, a, interval_info) :: acc
    | `Percent v as a -> (v * docsize / 100, a, interval_info) :: acc
    | `Full_content ->
        (full_size tongue_elt vert, `Full_content, interval_info) :: acc
  in
  let px_of_stop interval_info (stop : stop) acc =
    match stop with
    | #simple_stop as stop -> px_of_simple_stop interval_info stop acc
    | `Interval (start, stop) ->
        px_of_simple_stop `Start start (px_of_simple_stop `End stop acc)
  in
  let fst3 (x, _, _) = x in
  List.sort (fun a b -> compare (fst3 a) (fst3 b))
  @@ List.fold_right (px_of_stop `Point) stops []

let%client closest_stop ~speed ~maxsize size stops =
  let size =
    let sign = if speed < 0.0 then -1. else 1. in
    min maxsize
      (size
      + int_of_float
          (sign
          *. Float.(
               pow (inertia_parameter2 *. abs speed) (1. +. inertia_parameter3)
             )
          *. inertia_parameter1 /. inertia_parameter2
          )
      )
  in
  match
    (* Computes the stop with the minimum distance *)
    List.fold_left
      (fun ((closest_d, _, _, _) as closest) (px, stop, interval_info) ->
        let d = abs (size - px) in
        if closest_d < d
        then closest
        else if px <= maxsize
        then d, px, (stop, true), interval_info
        else abs (size - maxsize), maxsize, (`Px maxsize, true), `Point
      )
      (max_int, 0, (`Px 0, true), `Point)
      stops
  with
  (* If we are in an interval we will return the number of pixels *)
  | _, px, _, `Start when size > px -> `Px size, false
  | _, px, _, `End when size < px -> `Px size, false
  (* Otherwise we will return the stop *)
  | _, _, s, _ -> s

let%client rec stop_after ~maxsize ~speed size stops =
  match stops with
  | [] -> `Px 0, true
  | (_, _, `End) :: _ -> closest_stop ~speed ~maxsize size stops
  | (px, _, _) :: _ when px >= maxsize -> `Px maxsize, false
  | [(_, stop, _)] -> stop, true
  | (px, stop, _) :: _ when px >= size -> stop, true
  | _ :: l -> stop_after ~maxsize ~speed size l

let%client stop_before ~speed ~maxsize size stops =
  let stops = List.rev stops in
  let rec aux = function
    | [] -> `Px 0, true
    | (px, _, `Start) :: _ when px <= size ->
        closest_stop ~speed ~maxsize size stops
    | [(_, stop, _)] -> stop, true
    | (px, stop, _) :: _ when px <= size -> stop, true
    | _ :: l -> aux l
  in
  aux stops

let%client disable_transition elt =
  Manip.Class.add elt "notransition";
  Lwt_js_events.request_animation_frame ()

let%client enable_transition ~duration elt =
  (To_dom.of_element elt)##.style##.transitionDuration := duration;
  Manip.Class.remove elt "notransition";
  Lwt_js_events.request_animation_frame ()

(* Waits for the end of the transition of the transform of [elt]. Returns at
   once if there is none (the computed style did not change), or when it is
   cancelled ([elt] hidden, removed or moved again). *)
let%client transition_done elt =
  let is_transform animation =
    (* Only CSS transitions have [transitionProperty] *)
    Js.Optdef.case
      (Js.Unsafe.coerce animation)##.transitionProperty
      (fun () -> false)
      (fun property -> Js.to_string property = "transform")
  in
  match Array.find_opt is_transform (Js.to_array elt##getAnimations) with
  | None -> Lwt.return_unit
  | Some animation ->
      Lwt.catch
        (fun () -> Lwt.map ignore (Promise.to_lwt animation##.finished))
        (function Promise.Rejected _ -> Lwt.return_unit | e -> Lwt.reraise e)

let%client bind
    side
    stops
    init
    handle
    update
    set_before_signal
    set_after_signal
    set_swipe_pos
    elt =
  let open Lwt_js_events in
  let elt' = To_dom.of_element elt in
  let defaultduration = elt'##.style##.transitionDuration in
  let handle' = To_dom.of_element handle in
  let vert = side = `Top || side = `Bottom in
  let sign = match side with `Top | `Left -> -1. | _ -> 1. in
  let cl = if vert then clY else clX in
  let prev_speed = ref 0. in
  let currentstop = ref init in
  let startpos = ref 0. in
  let currentpos = ref 0. in
  let previouspos = ref 0. in
  let previoustimestamp = ref 0. in
  let startsize = ref 0. (* height or width of visible part in pixel *) in
  let animation_frame_requested = ref false in
  let last_move = ref 0 in
  let new_move () = incr last_move; !last_move in
  let set speed (stop, is_attractor) =
    let move = new_move () in
    currentstop := stop;
    let duration =
      if is_attractor
      then defaultduration
      else
        Js.string
          (Printf.sprintf "%.2fs"
             Float.(pow (inertia_parameter2 *. abs speed) inertia_parameter3)
          )
    in
    let* () = enable_transition ~duration elt in
    elt'##.style##.transform := make_stop elt side stop;
    set_before_signal stop;
    Lwt.async (fun () ->
        let* () = transition_done elt' in
        if !last_move = move then set_after_signal stop;
        Lwt.return_unit
    );
    Lwt.return_unit
  in
  Lwt.async (fun () ->
      (* Initialize size *)
      let maxsize = full_size elt vert in
      let px = px_of_simple_stop vert elt init in
      let stop = if px > maxsize then `Px maxsize else init in
      set 0. (stop, true)
  );
  let pos ev =
    try cl ev with _ -> !currentpos
    (* Firefox (at least on Linux) fails to get touchend touchlist ...
       I catch the exception and use !currentpos in that case ... *)
  in
  let compute_speed prev_speed prev_delta prev_timestamp delta =
    let timestamp = now () in
    let delta_t = timestamp -. prev_timestamp in
    let speed =
      if delta_t = 0.
      then prev_speed
      else
        let cur_speed = -.(sign *. (delta -. prev_delta)) /. delta_t in
        if delta_t >= average_time
        then cur_speed
        else
          (((average_time -. delta_t) *. prev_speed) +. (delta_t *. cur_speed))
          /. average_time
    in
    timestamp, speed
  in
  let next_stop speed pos =
    let dpos = sign *. (pos -. !previouspos) in
    let stops = px_of_stops elt vert stops in
    let newsize =
      truncate (!startsize +. (sign *. (!startpos -. !currentpos)))
    in
    let maxsize = full_size elt vert in
    if dpos < 0.
    then stop_after ~speed ~maxsize newsize stops
    else stop_before ~speed ~maxsize newsize stops
  in
  let set_tongue_position pos =
    elt'##.style##.transform
    := Js.string
       @@
       match side with
       | `Bottom -> pxb pos
       | `Top -> pxt pos
       | `Left -> pxl pos
       | `Right -> pxr pos
  in
  let ontouchmove ev _ =
    (* Also cancels a move started by an update during the swipe *)
    ignore (new_move ());
    let pos = cl ev in
    if pos <> !currentpos
    then (
      let timestamp, speed =
        compute_speed !prev_speed !currentpos !previoustimestamp pos
      in
      prev_speed := speed;
      previouspos := !currentpos;
      previoustimestamp := timestamp;
      currentpos := pos
    );
    if not !animation_frame_requested
    then (
      animation_frame_requested := true;
      let* () = Lwt_js_events.request_animation_frame () in
      animation_frame_requested := false;
      let d = sign *. (!startpos -. !currentpos) in
      let maxsize = full_size elt vert in
      let size = min (truncate (!startsize +. d)) maxsize in
      set_swipe_pos size; set_tongue_position size; Lwt.return_unit
    )
    else Lwt.return_unit
  in
  let ontouchend ev =
    let pos = pos ev in
    let _, speed =
      compute_speed !prev_speed !currentpos !previoustimestamp pos
    in
    set speed (next_stop speed pos)
  in
  let ontouchcancel ev =
    let pos = pos ev in
    let _, speed =
      compute_speed !prev_speed !currentpos !previoustimestamp pos
    in
    set speed (!currentstop, true)
  in
  let ontouchstart ev _ =
    (* The move that this swipe interrupts does not reach its stop *)
    ignore (new_move ());
    startpos := cl ev;
    currentpos := !startpos;
    previouspos := !startpos;
    previoustimestamp := now ();
    startsize := get_size ~side elt';
    (* To allow the user to stop the transition at the current position *)
    (* FIXME: This doesn't work too well when an adress bar appears while swiping *)
    set_tongue_position (truncate !startsize);
    elt'##.style##.transitionDuration := defaultduration;
    let following = touchmoves elt' ontouchmove in
    let release =
      Lwt.pick
        [ Lwt.map (fun ev () -> ontouchend ev) (touchend elt')
        ; Lwt.map (fun ev () -> ontouchcancel ev) (touchcancel elt')
        ]
    in
    let* () = disable_transition elt in
    let* release = release in
    (* Another finger can still be on the tongue *)
    Lwt.cancel following; release ()
  in
  Lwt.async (fun () -> touchstarts handle' ontouchstart);
  match update with
  | Some update ->
      Eliom.Lib.Dom_reference.retain elt'
        ~keep:(React.E.map (fun stop -> set 0.0 (stop, true)) update)
  | None -> ()

let%shared tongue
    ?(a = [])
    ?(side = `Bottom)
    ?(stops : stop list =
      [`Px 70; `Percent 100; `Interval (`Percent 100, `Full_content)])
    ?(init : simple_stop = `Px 70)
    ?handle
    ?update
    content =
  let a = (a :> Html_types.div_attrib attrib list) in
  let class_ = class_of_side side in
  let elt = D.div ~a:(a_class ["ot-tongue"; class_] :: a) content in
  let handle = match handle with None -> elt | Some h -> h in
  let before_signal =
    [%client
      ( React.S.create ~%init
        : simple_stop React.S.t * (?step:React.step -> simple_stop -> unit)
      )]
  in
  let after_signal =
    [%client
      ( React.S.create ~%init
        : simple_stop React.S.t * (?step:React.step -> simple_stop -> unit)
      )]
  in
  let swipe_pos =
    [%client
      ( let vert = ~%side = `Top || ~%side = `Bottom in
        React.S.create (px_of_simple_stop vert ~%elt ~%init)
        : int React.S.t * (?step:React.step -> int -> unit)
      )]
  in
  ignore
    [%client
      ( Lwt.async (fun () ->
            let* () = Nodeready.nodeready (To_dom.of_element ~%elt) in
            bind ~%side ~%stops ~%init ~%handle
              ~%(update : simple_stop React.E.t Eliom.Client_value.t option)
              (snd ~%before_signal) (snd ~%after_signal) (snd ~%swipe_pos) ~%elt;
            Lwt.return_unit
        )
        : unit
      )];
  let px_signal_before =
    [%client
      ( let vert = ~%side = `Top || ~%side = `Bottom in
        React.S.map (px_of_simple_stop vert ~%elt) (fst ~%before_signal)
        : int React.S.t
      )]
  in
  let px_signal_after =
    [%client
      ( let vert = ~%side = `Top || ~%side = `Bottom in
        React.S.map (px_of_simple_stop vert ~%elt) (fst ~%after_signal)
        : int React.S.t
      )]
  in
  { elt
  ; stop_signal_before = [%client (fst ~%before_signal : simple_stop React.S.t)]
  ; stop_signal_after = [%client (fst ~%after_signal : simple_stop React.S.t)]
  ; swipe_pos = [%client (fst ~%swipe_pos : int React.S.t)]
  ; px_signal_before
  ; px_signal_after
  }
