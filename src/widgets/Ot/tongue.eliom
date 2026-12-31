[%%shared
open Eliom.Content.Html
open Eliom.Content.Html.F]

[%%client
open Lwt.Syntax
open Js_of_ocaml]

(* In an interval, a tongue released at a given speed (in pixels per second)
   goes on for this time at most, in seconds: *)
let%client inertia_duration speed = sqrt (0.1 *. abs_float speed)

(* and for this distance, in pixels: *)
let%client inertia_distance speed = 0.1 *. speed *. inertia_duration speed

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

let%client documentsize vert =
  (if vert then snd else fst) (Size.get_document_size ())

let%client full_size tongue_elt vert =
  if vert
  then (To_dom.of_element tongue_elt)##.scrollHeight
  else (To_dom.of_element tongue_elt)##.scrollWidth

(* The place of the tongue on its axis, as a CSS translation, from the size of its
   visible part. Also gives the size from the place. *)
let%client place_of_size side size =
  match side with
  | `Bottom -> float (documentsize true) -. size
  | `Right -> -.size
  | `Top | `Left -> size

let%shared class_of_side = function
  | `Top -> "ot-tongue-top"
  | `Bottom -> "ot-tongue-bottom"
  | `Left -> "ot-tongue-left"
  | `Right -> "ot-tongue-right"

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
  let size = min maxsize (size + int_of_float (inertia_distance speed)) in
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

let%client rec stop_after ~speed ~maxsize size stops =
  match stops with
  | [] -> `Px 0, true
  | (_, _, `End) :: _ -> closest_stop ~speed ~maxsize size stops
  | (px, _, _) :: _ when px >= maxsize -> `Px maxsize, false
  | [(_, stop, _)] -> stop, true
  | (px, stop, _) :: _ when px >= size -> stop, true
  | _ :: l -> stop_after ~speed ~maxsize size l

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

let%client bind
    side
    stops
    init
    handle
    transition_duration
    update
    set_before_signal
    set_after_signal
    set_swipe_pos
    elt =
  let elt' = To_dom.of_element elt in
  let vert = side = `Top || side = `Bottom in
  let axis = if vert then `Y else `X in
  (* The place given by the style sheet: the tongue is not visible *)
  let place = ref (place_of_size side 0.) in
  let mobile =
    Swipe.create elt' ~transform:(fun offset ->
        Swipe.translate axis (!place +. offset)
    )
  in
  let current_stop = ref init in
  (* The stop where the tongue goes by itself *)
  let target = ref None in
  let set ?velocity ?(duration = transition_duration) stop =
    let new_place =
      place_of_size side (float (px_of_simple_stop vert elt stop))
    in
    target := Some stop;
    Swipe.move ~duration ?velocity ~by:(new_place -. !place)
      ~onend:(fun () ->
        target := None;
        set_after_signal stop
      )
      mobile
      (fun () ->
        place := new_place;
        elt'##.style##.transform := Js.string (Swipe.translate axis new_place);
        current_stop := stop;
        set_before_signal stop
      )
  in
  let maxsize () = full_size elt vert in
  set
    (let maxsize = maxsize () in
     if px_of_simple_stop vert elt init > maxsize then `Px maxsize else init
    );
  let size_at offset = truncate (place_of_size side (!place +. offset)) in
  (* The direction of the last move *)
  let size = ref 0 in
  let growing = ref true in
  let set_size s =
    if s <> !size then growing := s > !size;
    size := s
  in
  Swipe.gesture ~axis
    ~range:(fun () ->
      let offset size = place_of_size side size -. !place in
      let hidden = offset 0. and full = offset (float (maxsize ())) in
      min hidden full, max hidden full
    )
    ~onstart:(fun () ->
      target := None;
      size := size_at (Swipe.offset mobile)
    )
    ~onmove:(fun offset ->
      set_size (size_at offset);
      set_swipe_pos !size
    )
    ~onend:(fun ~velocity offset ->
      set_size (size_at offset);
      let speed =
        match side with
        | `Top | `Left -> velocity
        | `Bottom | `Right -> -.velocity
      in
      let next_stop = if !growing then stop_after else stop_before in
      let stop, is_attractor =
        next_stop ~speed ~maxsize:(maxsize ()) !size (px_of_stops elt vert stops)
      in
      let duration =
        if is_attractor then None else Some (inertia_duration speed)
      in
      set ~velocity ?duration stop
    )
    ~oncancel:(fun _ -> set !current_stop)
    (To_dom.of_element handle) mobile;
  Option.iter
    (fun update ->
      Eliom.Lib.Dom_reference.retain elt'
        ~keep:
          (React.E.map
             (Lib.after_react_step (fun stop ->
                  (* Do not restart the move, for example if the event comes
                     from the change of [stop_signal_before] *)
                  if !target <> Some stop then set stop
              )
             )
             update
          )
    )
    update

let%shared tongue
    ?(a = [])
    ?(side = `Bottom)
    ?(stops : stop list =
      [`Px 70; `Percent 100; `Interval (`Percent 100, `Full_content)])
    ?(init : simple_stop = `Px 70)
    ?handle
    ?(transition_duration = 0.4)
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
            bind ~%side ~%stops ~%init ~%handle ~%transition_duration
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
