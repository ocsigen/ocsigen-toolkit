[%%shared.start]

type state = Pulling | Ready | Loading | Succeeded | Failed

[%%client open Eliom.Content.Html]

module H = Eliom.Content.Html
open H.D

let%shared default_header : state option -> [> `Div] H.elt list =
  let open H in
  function
  | Some Loading -> [F.div ~a:[F.a_class ["ot-icon-animation-spinning"]] []]
  | _ -> []

[%%client
open Js_of_ocaml
open Lwt.Syntax

let bind ~drag_threshold ~scale ~timeout ~set_state ~after_pull container =
  let container = To_dom.of_element container in
  (* An exception in the header must not block the widget *)
  let set_state state =
    try set_state state
    with exn ->
      Console.console##error
        (Js.string ("Header failed with " ^ Printexc.to_string exn))
  in
  (* The content moves slower and slower. Offsets are distances of the finger. *)
  let place distance = scale *. sqrt (max 0. distance) in
  let distance_at_threshold = (drag_threshold /. scale) ** 2. in
  let resting = ref 0. in
  (* The user cannot catch the content on its way back: it would jump, because
     its position is not proportional to its offset. *)
  let busy = ref false in
  let translate distance = Swipe.translate `Y (place distance) in
  let mobile =
    Swipe.create container ~transform:(fun offset ->
        translate (!resting +. offset)
    )
  in
  let move ?onend distance =
    Swipe.move ~duration:0.5 ?onend ~by:(distance -. !resting) mobile (fun () ->
        resting := distance;
        container##.style##.transform := Js.string (translate distance)
    )
  in
  let move_back () =
    busy := true;
    move 0. ~onend:(fun () -> busy := false)
  in
  let refresh () =
    busy := true;
    set_state (Some Loading);
    move distance_at_threshold;
    Lwt.async (fun () ->
        let* succeeded =
          Lwt.catch
            (fun () ->
              Lwt.pick
                [ after_pull ()
                ; (let* () = Js_of_ocaml_lwt.Lwt_js.sleep timeout in
                   Lwt.return_false
                  )
                ]
            )
            (fun exn ->
              Console.console##error
                (Js.string ("Refresh failed with " ^ Printexc.to_string exn));
              Lwt.return_false
            )
        in
        let* () =
          (* To show the animation even if the refresh is very fast *)
          if succeeded
          then Js_of_ocaml_lwt.Lwt_js.sleep 0.7
          else Lwt.return_unit
        in
        set_state (Some (if succeeded then Succeeded else Failed));
        move_back ();
        Lwt.return_unit
    )
  in
  let cancel _ = set_state None; move_back () in
  Swipe.gesture ~axis:`Y ~scroll:true
    ~enabled:(fun () ->
      (* Only from the top of the page *)
      (not !busy) && snd (Dom_html.getDocumentScroll ()) <= 0.
    )
    ~range:(fun () -> 0., infinity)
    ~onmove:(fun distance ->
      set_state
        (Some (if place distance > drag_threshold then Ready else Pulling))
    )
    ~onend:(fun ~velocity:_ distance ->
      if place distance > drag_threshold then refresh () else cancel distance
    )
    ~oncancel:cancel container mobile]

let make
    ?(a : [< Html_types.div_attrib > `Class] H.attrib list = [])
    ?(app_only = true)
    ?(scale = 5.)
    ?(dragThreshold = 80.)
    ?(refresh_timeout = 20.)
    ?(header = [%shared default_header])
    ~(content : Html_types.div_content H.elt)
    (afterPull : (unit -> bool Lwt.t) Eliom.Client_value.t) =
  if app_only && not (Eliom.Client.is_client_app ())
  then div ~a [content]
  else
    let state_s, set_state = Eliom.Shared.React.S.create None in
    let headContainer =
      H.R.node
      @@ Eliom.Shared.React.S.map
           [%shared
             let open H in
             fun s ->
               D.div ~a:[D.a_class ["ot-pull-refresh-head-container"]]
               @@ Eliom.Shared.Value.local ~%header
               @@ s]
           state_s
    in
    let container =
      div ~a:[a_class ["ot-pull-refresh-container"]] [headContainer; content]
    in
    ignore
      [%client
        ( bind ~drag_threshold:~%dragThreshold ~scale:~%scale
            ~timeout:~%refresh_timeout
            ~set_state:(fun state -> ~%set_state state)
            ~after_pull:~%afterPull ~%container
          : unit
        )];
    let open H in
    ( F.div ~a:(F.a_class ["ot-pull-refresh-wrapper"] :: a) [container]
      :> [> `Div] elt
    )
