[%%shared open Js_of_ocaml]
[%%client open Js_of_ocaml_lwt]
[%%shared open Eliom.Content.Html]

type%shared axis = [`X | `Y]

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

let%client translate axis distance =
  match axis with
  | `X -> Printf.sprintf "translateX(%.2fpx)" distance
  | `Y -> Printf.sprintf "translateY(%.2fpx)" distance

(** {2 Moving an element} *)

(* An element following the finger *)
type%client swipe =
  { origin : float (* its offset when it was taken *)
  ; mutable position : float (* its current offset *)
  ; mutable history : (float * float) list
        (* its last offsets with their time in ms, last one first *)
  ; resting_transform : Js.js_string Js.t
  ; transition : Js.js_string Js.t
  }

type%client state =
  | Resting
  | Moving of {animation : Dom_html.animation Js.t; start : float}
  | Swiped of swipe

type%server t

type%client t =
  { elt : Dom_html.element Js.t
  ; transform : float -> string
  ; mutable state : state
  }

let%client create ~transform elt =
  {elt :> Dom_html.element Js.t; transform; state = Resting}

let%client offset t =
  match t.state with
  | Resting -> 0.
  | Swiped {position; _} -> position
  | Moving {animation; start} ->
      (* The progress takes the curve of the animation into account. There is
         none when the animation is finished. *)
      let progress effect_ =
        Js.Opt.to_option effect_##getComputedTiming##.progress
      in
      Option.bind (Js.Opt.to_option animation##.effect_) progress
      |> Option.fold ~none:0. ~some:(fun p -> start *. (1. -. Js.to_float p))

let%client draw t offset =
  t.elt##.style##.transform := Js.string (t.transform offset)

let%client no_transition t = t.elt##.style##.transition := Js.string "none"

(* Forgets the animation or the swipe: the element is at its resting position *)
let%client stop t =
  ( match t.state with
  | Resting -> ()
  | Moving {animation; _} -> animation##cancel
  | Swiped {resting_transform; transition; _} ->
      t.elt##.style##.transform := resting_transform;
      t.elt##.style##.transition := transition
  );
  t.state <- Resting

(* [time] is the last time when the finger was at the origin of the swipe *)
let%client start_swipe t ~time =
  let origin = offset t in
  stop t;
  let style = t.elt##.style in
  let swipe =
    { origin
    ; position = origin
    ; history = [time, origin]
    ; resting_transform = style##.transform
    ; transition = style##.transition
    }
  in
  t.state <- Swiped swipe;
  no_transition t;
  style##.willChange := Js.string "transform";
  draw t origin;
  swipe

let%client reduced_motion () =
  Js.to_bool
    (Dom_html.window##matchMedia (Js.string "(prefers-reduced-motion: reduce)"))##.
    matches

(* The curve is cubic-bezier(x1, y1, 0, 1): it starts with a slope of y1 / x1,
   and never goes beyond the final position if y1 <= 1. *)
let%client x1 = 0.2

(* The duration and the curve of a move from offset [start] to 0, which starts
   at [velocity] *)
let%client timing ~duration ~velocity start =
  (* The part of the move done in one second at this speed *)
  let speed = max 0. (-.velocity /. start) in
  let duration = min duration (1. /. (x1 *. speed)) in
  let y1 = x1 *. speed *. duration in
  duration, Printf.sprintf "cubic-bezier(%.2f, %.3f, 0, 1)" x1 y1

let%client animate t ~duration ~velocity ~from start =
  let duration, easing = timing ~duration ~velocity start in
  t.elt##animate_options
    object%js
      val transform = Js.array [|Js.string from|]
      val offset = Js.float 0.
    end
    (Dom_html.makeKeyframeAnimationOptions
       ~duration:(Js.float (duration *. 1000.))
       ~easing:(Js.string easing) ()
    )

(* The resting position is only in the style: the animation goes from the
   current position to what the style says. *)
let%client move ?(duration = 0.3) ?(velocity = 0.) ?(onend = ignore) ~by t f =
  let offset = offset t in
  let from = t.transform offset in
  let start = offset -. by in
  stop t;
  let style = t.elt##.style in
  (* A transition of the style sheet of the application would run at the same
     time as the animation. Reading the style applies the changes now. *)
  let transition = style##.transition in
  no_transition t;
  Fun.protect
    ~finally:(fun () -> style##.transition := transition)
    (fun () ->
      f ();
      ignore (Dom_html.window##getComputedStyle t.elt)##.transform
    );
  let finish () =
    style##.willChange := Js.string "";
    onend ()
  in
  if start = 0. || duration <= 0. || reduced_motion ()
  then finish ()
  else
    let animation = animate t ~duration ~velocity ~from start in
    t.state <- Moving {animation; start};
    animation##.onfinish :=
      Dom.handler (fun _ ->
          ( match t.state with
          | Moving m when m.animation == animation ->
              t.state <- Resting;
              finish ()
          | Resting | Moving _ | Swiped _ -> ()
          );
          Js._true
      );
    (* In JavaScript, the result of the assignment is the function, that React
       cannot compare if this is the end of the function of a signal *)
    ()

(** {2 Following a finger} *)

(* The distance in pixels from which the direction of a finger is known *)
let%client threshold = 5.

(* The speed at the release is the mean speed during this time, in ms *)
let%client velocity_time = 100.

type%client swipeable =
  { t : t
  ; handle : Dom_html.element Js.t
  ; axis : axis
  ; mouse : bool
  ; enabled : unit -> bool
  ; range : unit -> float * float
  ; onstart : unit -> unit
  ; onmove : float -> unit
  ; onend : velocity:float -> float -> unit
  ; oncancel : float -> unit
  }

type%client follower =
  { swipeable : swipeable
  ; mutable limits : (float * float) option (* None if it is disabled *)
  ; mutable swipe : swipe option (* None until the finger moves it *)
  }

type%client phase =
  | Undecided (* the finger did not move enough *)
  | Taken of
      { followers : follower list (* innermost first *)
      ; axis : axis
      ; from : float (* the position of the finger when it was taken *)
      }

(* A finger, or the mouse. There is only one at a time: the other fingers are
   ignored. *)
type%client pointer =
  { down : Dom_html.pointerEvent Js.t
  ; mutable x : float
  ; mutable y : float (* where the direction is computed from *)
  ; mutable time : float (* the time of its last event, in ms *)
  ; mutable swipeables : swipeable list (* outermost first *)
  ; mutable phase : phase
  ; mutable frame : Dom_html.animation_frame_request_id option
  ; mutable listeners : Dom_html.event_listener_id list
  }

let%client current : pointer option ref = ref None
let%client client_x ev = Js.to_float ev##.clientX
let%client client_y ev = Js.to_float ev##.clientY

let%client along axis ev =
  match axis with `X -> client_x ev | `Y -> client_y ev

let%client is_mouse ev = Js.to_string ev##.pointerType = "mouse"
let%client is_touch ev = Js.to_string ev##.pointerType = "touch"

(* The program can move the element during a swipe: it does not follow the
   finger any more. *)
let%client is_followed {swipeable = {t; _}; swipe; _} =
  match t.state, swipe with
  | Swiped current, Some swipe -> current == swipe
  | _ -> false

let%client limits {enabled; range; _} =
  if enabled () then Some (range ()) else None

(* The history up to the first position older than [velocity_time] *)
let%client rec recent ~time = function
  | ((t, _) as last) :: _ when time -. t >= velocity_time -> [last]
  | position :: history -> position :: recent ~time history
  | [] -> []

let%client set_position swipe ~time position =
  swipe.position <- position;
  swipe.history <- (time, position) :: recent ~time swipe.history

(* There is no event when the finger does not move: until the next event, it is
   where the last one says. *)
let%client velocity swipe ~time =
  match List.rev (recent ~time swipe.history) with
  | _ when swipe.position = swipe.origin ->
      (* The finger now moves an element inside this one *)
      0.
  | (t, position) :: _ when time > t ->
      (swipe.position -. position) /. min velocity_time (time -. t) *. 1000.
  | _ -> 0.

(* Shares the move of the finger between the followers: each one takes what it
   can, and leaves the rest to the next one. *)
let%client rec share ~previous_time ~time distance = function
  | [] -> ()
  | follower :: followers ->
      let {swipeable = {t; onstart; _} as swipeable; swipe; _} = follower in
      (* The program can have moved an element that waits for its turn *)
      if Option.is_none swipe && distance <> 0.
      then follower.limits <- limits swipeable;
      let origin = match swipe with Some s -> s.origin | None -> offset t in
      let position =
        match follower.limits with
        | None -> origin
        | Some (min_offset, max_offset) ->
            min (max origin max_offset)
              (max (min origin min_offset) (origin +. distance))
      in
      ( match swipe with
      | Some swipe -> set_position swipe ~time position
      | None when position <> origin ->
          let swipe = start_swipe t ~time:previous_time in
          follower.swipe <- Some swipe;
          onstart ();
          set_position swipe ~time position
      | None -> ()
      );
      (* Not exactly 0 if it is always computed, because of the rounding *)
      let rest =
        if position = origin +. distance
        then 0.
        else distance -. (position -. origin)
      in
      share ~previous_time ~time rest followers

let%client draw_followers followers =
  List.iter
    (fun ({swipeable = {t; onmove; _}; swipe; _} as follower) ->
      match swipe with
      | Some {position; _} when is_followed follower ->
          draw t position; onmove position
      | _ -> ()
    )
    followers

(* An animated element does not move while a finger is on it: the finger can
   take it, or only touch it. *)
let%client pause t =
  match t.state with
  | Moving {animation; _} when Js.to_string animation##.playState = "running" ->
      animation##pause;
      (* Without this, the animation goes on until the next frame, and the
         progress is not the one of the display in Firefox *)
      animation##.currentTime := animation##.currentTime
  | Resting | Moving _ | Swiped _ -> ()

let%client resume t =
  match t.state with
  | Moving {animation; _} when Js.to_string animation##.playState = "paused" ->
      animation##play
  | Resting | Moving _ | Swiped _ -> ()

(* The click that follows a swipe with a mouse or a pen *)
let%client ignore_click () =
  let listener =
    Dom_html.addEventListener Dom_html.window Dom_html.Event.click
      (Dom_html.handler (fun ev ->
           Dom_html.stopPropagation ev;
           Js._false
       )
      )
      Js._true
  in
  ignore
    (Dom_html.window##setTimeout
       (Js.wrap_callback (fun () -> Dom_html.removeEventListener listener))
       (Js.float 0.)
    )

(* [time] is None if the browser interrupted the swipe *)
let%client release pointer time =
  current := None;
  List.iter Dom_html.removeEventListener pointer.listeners;
  Option.iter (fun id -> Dom_html.window##cancelAnimationFrame id) pointer.frame;
  let followers =
    match pointer.phase with
    | Undecided -> []
    | Taken {followers; _} ->
        if not (is_touch pointer.down) then ignore_click ();
        followers
  in
  Fun.protect
    (fun () ->
      List.iter
        (fun ({swipeable = {onend; oncancel; _}; swipe; _} as follower) ->
          match swipe with
          | Some swipe when is_followed follower -> (
            match time with
            | Some time -> onend ~velocity:(velocity swipe ~time) swipe.position
            | None -> oncancel swipe.position
          )
          | _ -> ()
        )
        followers
    )
    ~finally:(fun () ->
      (* The elements that [onend] or [oncancel] did not move *)
      List.iter
        (fun ({swipeable = {t; _}; _} as follower) ->
          if is_followed follower then move ~by:0. t ignore
        )
        followers;
      List.iter (fun {t; _} -> resume t) pointer.swipeables
    )

let%client can_move distance {swipeable = {t; _}; limits; _} =
  match limits with
  | None -> false
  | Some (min, max) -> if distance > 0. then offset t < max else offset t > min

(* Whether the browser can scroll [elt] when the finger moves by [distance] *)
let%client can_scroll axis distance elt =
  let style = Dom_html.window##getComputedStyle elt in
  let overflow, position, visible, size =
    match axis with
    | `X ->
        ( style##.overflowX
        , elt##.scrollLeft
        , elt##.clientWidth
        , elt##.scrollWidth )
    | `Y ->
        ( style##.overflowY
        , elt##.scrollTop
        , elt##.clientHeight
        , elt##.scrollHeight )
  in
  let position = Js.to_float position in
  let hidden = float (size - visible) in
  (* The position goes from [-hidden] to 0 if the content starts at the right or
     at the bottom *)
  let flex_direction = Js.to_string style##.flexDirection in
  let from_end =
    match axis with
    | `X ->
        let right_to_left = Js.to_string style##.direction = "rtl" in
        right_to_left <> (flex_direction = "row-reverse")
    | `Y -> flex_direction = "column-reverse"
  in
  let first = if from_end then -.hidden else 0. in
  (match Js.to_string overflow with "auto" | "scroll" -> true | _ -> false)
  &&
  if distance > 0.
  then position > first +. 1.
  else position < first +. hidden -. 1.

(* Whether the browser can scroll an element between [elt] and [handle] *)
let%client rec scrolls_inside handle axis distance elt =
  (not (Js.strict_equals elt handle))
  && (can_scroll axis distance elt
     || Js.Opt.case elt##.parentNode
          (fun () -> false)
          (fun parent ->
            (* Not Dom_html.CoerceTo, which refuses the SVG elements *)
            Js.Opt.case
              (Dom.CoerceTo.element parent)
              (fun () -> false)
              (fun parent ->
                scrolls_inside handle axis distance (Dom_html.element parent)
              )
          )
     )

(* Finds the direction of the finger, and the elements that will follow it *)
let%client decide pointer ev =
  let dx = client_x ev -. pointer.x and dy = client_y ev -. pointer.y in
  if max (abs_float dx) (abs_float dy) >= threshold
  then
    let axis, distance =
      if abs_float dx > abs_float dy then `X, dx else `Y, dy
    in
    match
      List.rev (List.filter (fun s -> s.axis = axis) pointer.swipeables)
    with
    | [] -> release pointer None
    | {handle; _} :: _
      when (not (is_mouse ev))
           && Js.Opt.case pointer.down##.target
                (fun () -> false)
                (scrolls_inside handle axis distance) ->
        release pointer None
    | swipeables ->
        let followers =
          List.map
            (fun swipeable ->
              {swipeable; limits = limits swipeable; swipe = None}
            )
            swipeables
        in
        if List.exists (can_move distance) followers
        then
          (* They move from the next event, without a jump *)
          pointer.phase <- Taken {followers; axis; from = along axis ev}
        else (
          (* They can move if the finger goes back *)
          pointer.x <- client_x ev;
          pointer.y <- client_y ev
        )

let%client follow pointer ev =
  (match pointer.phase with Undecided -> decide pointer ev | Taken _ -> ());
  match pointer.phase with
  | Undecided -> ()
  | Taken {followers; axis; from} ->
      let previous_time = pointer.time in
      pointer.time <- Js.to_float ev##.timeStamp;
      share ~previous_time ~time:pointer.time (along axis ev -. from) followers;
      if Option.is_none pointer.frame
      then
        pointer.frame <-
          Some
            (Dom_html.window##requestAnimationFrame
               (Js.wrap_callback (fun _ ->
                    pointer.frame <- None;
                    draw_followers followers
                )
               )
            )

let%client listen pointer =
  let on typ f =
    Dom_html.addEventListener Dom_html.window typ
      (Dom_html.handler (fun ev ->
           if ev##.pointerId = pointer.down##.pointerId then f ev;
           Js._true
       )
      )
      Js._true
  in
  let prevent typ =
    Dom_html.addEventListener Dom_html.window typ
      (Dom_html.handler (fun _ -> Js._false))
      Js._true
  in
  let finish ev = release pointer (Some (Js.to_float ev##.timeStamp)) in
  [ on Dom_html.Event.pointermove (fun ev ->
        (* The button can be released outside of the window *)
        if ev##.buttons = 0 then finish ev else follow pointer ev
    )
  ; on Dom_html.Event.pointerup finish
  ; on Dom_html.Event.pointercancel (fun _ -> release pointer None)
  ]
  @
  if is_mouse pointer.down
  then
    [ prevent Dom_html.Event.dragstart
    ; prevent (Dom_html.Event.make "selectstart")
    ]
  else []

let%client on_text_field ev =
  Js.Opt.case ev##.target
    (fun () -> false)
    (fun target ->
      Js.Opt.test
        (target##closest
           (Js.string "input, textarea, select, [contenteditable]")
        )
    )

(* The event goes from the innermost swipeable element to the outermost one *)
let%client press swipeable ev =
  if
    Js.to_bool ev##.isPrimary
    && ((not (is_mouse ev))
       || (swipeable.mouse && ev##.button = 0 && not (on_text_field ev))
       )
  then (
    ( match !current with
    | Some pointer when Js.strict_equals pointer.down ev ->
        pointer.swipeables <- swipeable :: pointer.swipeables
    | previous ->
        (* The browser did not tell the end of the previous one *)
        Option.iter (fun pointer -> release pointer None) previous;
        let pointer =
          { down = ev
          ; x = client_x ev
          ; y = client_y ev
          ; time = Js.to_float ev##.timeStamp
          ; swipeables = [swipeable]
          ; phase = Undecided
          ; frame = None
          ; listeners = []
          }
        in
        pointer.listeners <- listen pointer;
        current := Some pointer
    );
    if swipeable.enabled () then pause swipeable.t
  )

let%client is_taken () =
  match !current with
  | Some {phase = Taken _; _} -> true
  | Some {phase = Undecided; _} | None -> false

let%client gesture
    ?(axis = `X)
    ?(mouse = false)
    ?(scroll = false)
    ?(enabled = fun () -> true)
    ?(range = fun () -> neg_infinity, infinity)
    ?(onstart = ignore)
    ?(onmove = ignore)
    ~onend
    ?(oncancel = ignore)
    handle
    t =
  let handle = (handle :> Dom_html.element Js.t) in
  let swipeable =
    {t; handle; axis; mouse; enabled; range; onstart; onmove; onend; oncancel}
  in
  (* What the browser handles itself. It sends no more event to the program for
     these moves. *)
  let touch_action =
    match axis with `X -> "pan-y pinch-zoom" | `Y -> "pan-x pinch-zoom"
  in
  if not scroll
  then
    ignore
      (handle##.style##setProperty
         (Js.string "touch-action") (Js.string touch_action) Js.undefined
      );
  ignore
    (Dom_html.addEventListener handle Dom_html.Event.pointerdown
       (Dom_html.handler (fun ev -> press swipeable ev; Js._true))
       Js._false
    );
  (* The browser scrolls if this is not prevented from the first event. For a
     same move, it sends pointermove before touchmove. *)
  ignore
    (Dom_html.addEventListenerWithOptions handle Dom_html.Event.touchmove
       ~passive:Js._false
       (Dom_html.handler (fun ev ->
            if is_taken () && Js.to_bool ev##.cancelable
            then Dom.preventDefault ev;
            Js._true
        )
       )
    )

(** {2 Previous implementation} *)

let%client threshold = 0.
let%client px_of_int v = Js.string (string_of_int v ^ "px")

let%client identifier ev =
  Js.Optdef.case
    ev##.changedTouches##(item 0)
    (fun () -> 0)
    (fun a -> a##.identifier)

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
