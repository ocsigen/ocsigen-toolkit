[%%shared.start]

(** Elements moved with a finger.

    {!bind} is enough for an element that the user can move between two limits.
    The other functions, on the client only, are what the widgets of the
    toolkit ({!Carousel}, {!Drawer}, {!Tongue}...) are made of. Use them to
    write your own ones.

    The element follows the finger, then goes to its final position with an
    animation that starts at the speed of the finger. The browser runs this
    animation outside of the main thread, so it stays smooth while the program
    is busy. The user can catch the element during the animation.

    {b Nested elements.} If several nested elements can move along the axis of
    the swipe, the innermost one moves first. When it reaches its limit, the
    next one takes the rest of the move, and gives it back if the finger comes
    back.

    {3 Example}

    In this list, a line goes away if you swipe it far enough to the left, or
    fast, and comes back otherwise. By default the element only follows a
    finger. Here the mouse can move it too, with [~mouse:true].

    {%html:<!--wodoc:iframe src="../../../demo/index.html#swipe" title="Live demo of Ot.Swipe" width=375 height=262 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#swipe}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/swipe.css}its
    style sheet}.

    {@ocaml file=swipe.ml[
    open Js_of_ocaml
    open Eliom.Content.Html
    open Lwt.Syntax

    (* A line that goes away when you swipe it far enough to the left, or fast *)
    let line name =
      let line = D.div ~a:[D.a_class ["demo-line"]] [D.txt name] in
      let width () = float (To_dom.of_element line)##.offsetWidth in
      let compute_final_pos ~velocity pos =
        (* Where the line would be 0.2 seconds later at this speed *)
        let target = pos +. (0.2 *. velocity) in
        if target < -.width () /. 3. then -.width () else 0.
      in
      (* The user can still catch the line while it goes away *)
      let leaving = ref false in
      let onstart _ = leaving := false in
      let onend final_pos =
        leaving := final_pos < 0.;
        if !leaving
        then
          Lwt.async (fun () ->
              let+ () = Js_of_ocaml_lwt.Lwt_js.sleep 0.3 in
              if !leaving then Manip.removeSelf line
          )
      in
      let _move_to =
        Ot.Swipe.bind ~mouse:true ~transition_duration:0.3
          ~min:(fun () -> -.width ())
          ~max:(fun () -> 0.)
          ~compute_final_pos ~onstart ~onend line
      in
      line

    let demo () =
      let list = D.div ~a:[D.a_class ["demo-lines"]] [] in
      let fill _ =
        Manip.replaceChildren list (List.map line ["Flour"; "Eggs"; "Milk"; "Salt"])
      in
      fill ();
      [list; F.button ~a:[F.a_onclick fill] [F.txt "Fill the list again"]]
    ]}

    The toolkit has no style sheet for this module.

    {3 In a client-server application}

    The element can also be created in shared code. For example, this card can be
    swiped to the left to show what is behind it:

    {[
      let%shared card content =
        let card = D.div ~a:[D.a_class ["card"]] content in
        let _move_to =
          Ot.Swipe.bind
            ~min:[%client fun () -> -100.]
            ~max:[%client fun () -> 0.]
            ~compute_final_pos:
              [%client
                fun ~velocity x ->
                  if x +. (0.2 *. velocity) < -50. then -100. else 0.]
            card
        in
        card
    ]} *)

(** {2 Moving an element} *)

type axis = [`X | `Y]

val bind :
     ?axis:axis
  -> ?mouse:bool
  -> ?transition_duration:float
  -> ?min:(unit -> float) Eliom.Client_value.t
  -> ?max:(unit -> float) Eliom.Client_value.t
  -> compute_final_pos:(velocity:float -> float -> float) Eliom.Client_value.t
  -> ?onstart:(float -> unit) Eliom.Client_value.t
  -> ?onmove:(float -> unit) Eliom.Client_value.t
  -> ?onend:(float -> unit) Eliom.Client_value.t
  -> Html_types.div_content Eliom.Content.Html.elt
  -> (?duration:float -> float -> unit) Eliom.Client_value.t
(** [bind ~compute_final_pos elt] makes [elt] movable with a finger, along the
    horizontal axis by default. Positions are in pixels, from the place of the
    element in the page. It returns a function that moves the element to a
    position. Use [~duration:0.] to move it without animation.

    [compute_final_pos ~velocity pos] is the final position of an element
    released at position [pos], with a speed of [velocity] pixels per second.
    Use [(fun ~velocity:_ pos -> pos)] if you want it to stay where it was
    released.

    [min] and [max] limit the move of the finger.

    [onstart], [onmove] and [onend] are called with the position when the
    element starts to follow the finger, at each move, and with the final
    position when it is released. They are not called for a touch that does not
    move the element. [onend] is not called if the program moves the element
    during the swipe.

    [transition_duration] is the maximum duration of the animation, in seconds
    (0.3 by default). It is shorter after a fast swipe.

    See [gesture] for [mouse].

    The element has class [ot-swiping] from the beginning of the swipe to the end
    of the animation. The module sets the CSS property [transform] of the
    element: do not use it for something else. *)

(** {2 Writing a widget}

    If {!bind} is not enough, use the functions [create], [gesture] and [move].
    They exist only in the client API.

    For example, take a panel fixed at the bottom of the screen, such as a menu or
    a notification. The user closes it by swiping it down. If the finger goes down
    by more than half of the panel, or fast enough, the panel leaves the screen,
    and [on_close] is called, for example to remove it from the page. Otherwise it
    comes back to its place:

    {[
      let%client close_with_swipe panel on_close =
        let panel = To_dom.of_element panel in
        let swipe =
          Ot.Swipe.create panel ~transform:(Ot.Swipe.translate `Y)
        in
        let closed = ref false in
        Ot.Swipe.gesture ~axis:`Y
          ~enabled:(fun () -> not !closed)
          ~range:(fun () -> 0., infinity) (* only down *)
          ~onend:(fun ~velocity y ->
            let height = float panel##.offsetHeight in
            (* Where it would be 0.2 seconds later at this speed *)
            if y +. (0.2 *. velocity) > height /. 2.
            then (
              closed := true;
              Ot.Swipe.move ~velocity ~by:height ~onend:on_close swipe
                (fun () ->
                  (* Its new place is below the screen *)
                  panel##.style##.transform :=
                    Js.string (Ot.Swipe.translate `Y height))))
          panel swipe
    ]} *)

type t
(** An element that a finger or the program moves along an axis.

    The {e resting position} of the element is the one that its style gives
    (classes, style sheets, inline style): the widget decides it, as usual. The
    swipes and the animations are temporary changes over this style. They are
    described by an {e offset}, in pixels from the resting position.

    While the element moves, change its resting position only with [move] or
    [update]. Otherwise the element jumps, or the change is lost.

    During these changes, the module sets the CSS properties [transform],
    [transition] and [will-change] in the inline style of the element. Then it
    restores the first two, and removes [will-change].

    The functions below exist on the client only. *)

[%%client.start]

open Js_of_ocaml

val create : transform:(float -> string) -> #Dom_html.element Js.t -> t
(** [create ~transform elt]: [transform offset] is the value of the CSS
    property [transform] that puts [elt] at [offset] from its current resting
    position. Between two offsets, the browser interpolates the values: if it is
    not a translation proportional to [offset], the element jumps when the user
    catches it during an animation.

    For a rotation of more than half a turn, the resting position must be in the
    inline style, not in a class: otherwise WebKit takes the shortest way. *)

val translate : axis -> float -> string
(** [translate axis distance] is the CSS transform that moves an element by
    [distance] pixels. *)

val offset : t -> float
(** The current distance to the resting position: 0 if the element does not
    move. *)

val move :
     ?duration:float
  -> ?velocity:float
  -> ?onend:(unit -> unit)
  -> by:float
  -> t
  -> (unit -> unit)
  -> unit
(** [move ~by t f] calls [f], which changes the style of the element. Its new
    resting position must be at [by] pixels from the previous one. Then the
    element goes there from its current position, with an animation. Use
    [~by:0. ignore] to bring the element back.

    [duration] is the maximum duration, in seconds (0.3 by default), and
    [velocity] the initial speed, in pixels per second (0 by default).

    [onend] is called at the end of the animation, or at once if there is
    nothing to animate (for example if the user prefers reduced motion). It is
    not called if a swipe or another move interrupts this one.

    If the element was following a finger, it does not follow it any more. *)

val update : t -> (unit -> unit) -> unit
(** [update t f] calls [f], which changes the resting position of the element,
    for example because the size of its content changed. The offset stays the
    same, contrary to {!move}: if the element follows a finger or is animated, it
    goes on, and ends at the new resting position. The functions [transform] and
    [range] are called again: [range] must not call [update]. *)

val gesture :
     ?axis:axis
  -> ?mouse:bool
  -> ?scroll:bool
  -> ?enabled:(unit -> bool)
  -> ?range:(unit -> float * float)
  -> ?onstart:(unit -> unit)
  -> ?onmove:(float -> unit)
  -> onend:(velocity:float -> float -> unit)
  -> ?oncancel:(float -> unit)
  -> #Dom_html.element Js.t
  -> t
  -> unit
(** [gesture ~onend handle t] makes the element [t] follow a finger that moves
    on [handle] along [axis] ([`X] by default).

    The element does not take the swipe if [enabled] returns false. Otherwise,
    [range] returns its minimum and maximum offsets for this swipe (no limit by
    default). If the element cannot move in the direction of the finger, it does
    not take the swipe. These functions are called until the element starts to
    follow the finger: a change after that does not interrupt the swipe. To
    change the limits during a swipe, use {!update}.

    [onstart] is called when the element starts to follow the finger, [onmove]
    with its offset at most once per frame, and [onend ~velocity offset] when it
    is released, with its speed in pixels per second. [onend] decides where the
    element goes, by calling {!move}. If it does not, the element comes back to
    its resting position.

    [oncancel] is called instead of [onend] if the browser interrupts the swipe:
    the element comes back to its resting position. None of them is called if
    the program moves the element during the swipe.

    If [mouse] is true (false by default), the user can also move the element
    with the main button of a mouse. It is not possible any more to select the
    text of the element.

    If [scroll] is true (false by default), the browser can scroll the page along
    the same axis when the element does not take the swipe.

    The browser always scrolls the scrollable elements inside [handle], as long as
    they can scroll in the direction of the finger. To exclude another element
    inside [handle], stop the propagation of its [pointerdown] events.

    Only one finger is followed at a time in the whole page. The function sets
    the CSS property [touch-action] of [handle], unless [scroll] is true. *)

(**/**)

val clX : Dom_html.touchEvent Js.t -> float
val clY : Dom_html.touchEvent Js.t -> float
