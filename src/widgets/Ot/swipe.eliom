open%client Js_of_ocaml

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
  ; mutable resting_transform : Js.js_string Js.t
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

(* [f] changes the style. A transition of the style sheet of the application
   would run at the same time as the animation. Reading the style applies the
   changes now. *)
let%client without_transition t f =
  let style = t.elt##.style in
  let transition = style##.transition in
  no_transition t;
  Fun.protect
    ~finally:(fun () -> style##.transition := transition)
    (fun () ->
      f ();
      ignore (Dom_html.window##getComputedStyle t.elt)##.transform
    )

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

(* The animation goes from [from] to the resting position. Without a last
   keyframe, the browser takes this position from the style: it can come from a
   class. But WebKit then takes the shortest way for a rotation, and forgets the
   turns of a wheel. So the position is in the keyframes if it is in the inline
   style. Chromium and Firefox give it back with 6 significant digits: the
   difference is only visible for a very long element. *)
let%client keyframes t from =
  let from = Js.string from in
  let resting = t.elt##.style##.transform in
  object%js
    val transform =
      Js.array (if resting##.length = 0 then [|from|] else [|from; resting|])

    (* Of the first keyframe: alone, it would be the last one *)
    val offset = Js.float 0.
  end

let%client animate t ~duration ~velocity ~from start =
  let duration, easing = timing ~duration ~velocity start in
  t.elt##animate_options (keyframes t from)
    (Dom_html.makeKeyframeAnimationOptions
       ~duration:(Js.float (duration *. 1000.))
       ~easing:(Js.string easing) ()
    )

let%client move ?(duration = 0.3) ?(velocity = 0.) ?(onend = ignore) ~by t f =
  let offset = offset t in
  let from = t.transform offset in
  let start = offset -. by in
  stop t;
  without_transition t f;
  let finish () =
    t.elt##.style##.willChange := Js.string "";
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

let%client update t f =
  without_transition t (fun () ->
      match t.state with
      | Resting -> f ()
      | Moving {animation; start} ->
          f ();
          (* The progress of the animation does not change *)
          Js.Opt.iter animation##.effect_ (fun effect_ ->
              let effect_ : Dom_html.keyframeEffect Js.t =
                Js.Unsafe.coerce effect_
              in
              effect_##setKeyframes (keyframes t (t.transform start))
          )
      | Swiped swipe ->
          let style = t.elt##.style in
          style##.transform := swipe.resting_transform;
          f ();
          swipe.resting_transform <- style##.transform;
          draw t swipe.position
  );
  match !current with
  | Some {phase = Taken {followers; _}; _} ->
      List.iter
        (fun ({swipeable; _} as follower) ->
          if swipeable.t == t && is_followed follower
          then follower.limits <- Some (swipeable.range ())
        )
        followers
  | Some {phase = Undecided; _} | None -> ()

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

(** {2 Ready to use} *)

let%shared bind
    ?(axis = `X)
    ?(mouse = false)
    ?(transition_duration = 0.3)
    ?(min : (unit -> float) Eliom.Client_value.t option)
    ?(max : (unit -> float) Eliom.Client_value.t option)
    ~(compute_final_pos :
       (velocity:float -> float -> float) Eliom.Client_value.t
       )
    ?(onstart : (float -> unit) Eliom.Client_value.t option)
    ?(onmove : (float -> unit) Eliom.Client_value.t option)
    ?(onend : (float -> unit) Eliom.Client_value.t option)
    (elt : Html_types.div_content elt) =
  [%client
    ( let axis = (~%axis :> axis) in
      let elt' = To_dom.of_element ~%elt in
      let resting = ref 0. in
      let call f offset = Option.iter (fun f -> f (!resting +. offset)) f in
      let limit default = Option.fold ~none:default ~some:(fun f -> f ()) in
      let t =
        create elt' ~transform:(fun offset ->
            translate axis (!resting +. offset)
        )
      in
      let move_to ?(duration = ~%transition_duration) ?velocity position =
        move ~duration ?velocity ~by:(position -. !resting)
          ~onend:(fun () -> Manip.Class.remove ~%elt "ot-swiping")
          t
          (fun () ->
            resting := position;
            elt'##.style##.transform := Js.string (translate axis position)
          )
      in
      gesture ~axis ~mouse:~%mouse
        ~range:(fun () ->
          limit neg_infinity ~%min -. !resting, limit infinity ~%max -. !resting
        )
        ~onstart:(fun () ->
          Manip.Class.add ~%elt "ot-swiping";
          call ~%onstart (offset t)
        )
        ~onmove:(call ~%onmove)
        ~onend:(fun ~velocity offset ->
          let position = ~%compute_final_pos ~velocity (!resting +. offset) in
          Option.iter (fun f -> f position) ~%onend;
          move_to ~velocity position
        )
        ~oncancel:(fun _ ->
          Option.iter (fun f -> f !resting) ~%onend;
          move_to !resting
        )
        elt' t;
      fun ?duration position -> move_to ?duration position
      : ?duration:float -> float -> unit
    )]
