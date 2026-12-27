[%%shared.start]

(** {2 Tongue}

    A panel that comes from a side of the screen and stops at the positions that
    you choose. The user moves it with a finger on a touch screen, and the
    program with a React event.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#tongue" title="Live demo of Ot.Tongue" width=375 height=280 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#tongue}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/tongue.css}its
    style sheet}.

    Here the tongue has two positions: 70 pixels, or its whole content.

    {@ocaml file=tongue.ml[
    open Eliom.Content.Html

    let demo () =
      let update, move = React.E.create () in
      let tongue =
        Ot.Tongue.tongue ~side:`Bottom
          ~stops:[`Px 70; `Full_content]
          ~init:(`Px 70) ~update
          [ F.div
              ~a:[F.a_class ["demo-tongue"]]
              [ F.p [F.txt "Drag me up and down with your finger,"]
              ; F.p [F.txt "or use the buttons."]
              ]
          ]
      in
      [ F.button ~a:[F.a_onclick (fun _ -> move `Full_content)] [F.txt "Open"]
      ; F.button ~a:[F.a_onclick (fun _ -> move (`Px 70))] [F.txt "Close"]
      ; (tongue.Ot.Tongue.elt :> Html_types.div_content elt)
      ]
    ]}

    [ot_tongue.css] is required. The demo adds the colors. *)

type simple_stop = [`Percent of int | `Px of int | `Full_content]

type stop =
  [ `Percent of int
  | `Px of int
  | `Full_content
  | `Interval of simple_stop * simple_stop ]

type tongue =
  { elt : Html_types.div Eliom.Content.Html.D.elt
  ; stop_signal_before : simple_stop React.S.t Eliom.Client_value.t
  ; stop_signal_after : simple_stop React.S.t Eliom.Client_value.t
  ; swipe_pos : int React.S.t Eliom.Client_value.t
  ; px_signal_before : int React.S.t Eliom.Client_value.t
  ; px_signal_after : int React.S.t Eliom.Client_value.t
  }
(** Signals contain the current
    position of the tongue, as a [simple_stop] or as [int].
    Before (resp. after) signals are triggered before (resp. after) the move.
    After signals only get the stop of the last move, when it ends: they are not
    updated for a move replaced by another one or interrupted by a swipe.
    [swipe_pos] represents the position during the swipe of the user *)

val tongue :
     ?a:[< Html_types.div_attrib] Eliom.Content.Html.attrib list
  -> ?side:[`Bottom | `Left | `Right | `Top]
  -> ?stops:stop list
  -> ?init:simple_stop
  -> ?handle:Html_types.div_content Eliom.Content.Html.elt
  -> ?transition_duration:float
  -> ?update:simple_stop React.event Eliom.Client_value.t
  -> [< Html_types.div_content_fun] Eliom.Content.Html.elt list
  -> tongue
(**
   A tongue is an expandable panel that can appear from a side of the screen
   (usually top or bottom). It is usually intended for touchscreen interfaces.
   It takes its content as main parameter.

   This function takes the content of the tongue and returns a value of type
   [tongue].

   [?side] is the side of the screen where the tongue is attached.
   By default [`Bottom].

   [?stops] is the list of positions you want the tongue to stick to.
   By default,
   it is [[`Px 70; `Percent 100; `Interval (`Percent 100, `Full_content)]],
   which means: only 70 pixels visible,
   screen size, and any value between screen size
   and content size.

   The percentage is given w.r.t. windows height or width.
   Size of the tongue will never exceed content size.

   [?init] is the initial position of the tongue. Usually element of [~stops].
   By default [`Px 70].

   [?handle] is the element that will we used as handle to move the tongue
   (usually an element of the content).
   It must be a D element.
   By default, it is the whole tongue.

   [?transition_duration] is the maximum duration of the move to a stop, in
   seconds (0.4 by default). A move inside an interval can be longer: it depends
   on the speed of the finger.

   [?update] is a react event you can use to command the tongue position
   from outside.

*)
