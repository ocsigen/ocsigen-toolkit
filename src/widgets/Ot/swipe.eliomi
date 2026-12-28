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
    back. *)

type axis = [`X | `Y]

open Js_of_ocaml

val bind :
     ?transition_duration:float
  -> ?min:(unit -> int) Eliom.Client_value.t
  -> ?max:(unit -> int) Eliom.Client_value.t
  -> compute_final_pos:
       (Dom_html.touchEvent Js.t -> int -> int) Eliom.Client_value.t
  -> ?onstart:(Dom_html.touchEvent Js.t -> int -> unit) Eliom.Client_value.t
  -> ?onmove:(Dom_html.touchEvent Js.t -> int -> unit) Eliom.Client_value.t
  -> ?onend:(Dom_html.touchEvent Js.t -> int -> unit) Eliom.Client_value.t
  -> Html_types.div_content Eliom.Content.Html.elt
  -> unit
(**
   [bind ~compute_final_pos elt] makes [elt] left-right
   swipable on touch screens.
   [compute_final_pos] is a function that will compute the final position
   of the element w.r.t. the position where it has been released (in pixels).
   Use [(fun _ p -> p)] if you want it to stay where it was released.
   The position it receives is between [min] and [max]. It is not called, nor
   [onend], for a touch that did not move the element.

   Use [?min] and [?max] if you want to limit the move.
   If outside range, events will be propagated to parent
   (which makes it possible to have a swipeable element inside another one).

   [?onstart] and [?onmove] and [?onend]
   can be used to execute some side effect on touch start, touch move and
   touch end. The second parameter is the current move.
 *)

(** {2 Writing a widget} *)

type t
(** An element that a finger or the program moves along an axis.

    The {e resting position} of the element is the one that its style gives
    (classes, style sheets, inline style): the widget decides it, as usual. The
    swipes and the animations are temporary changes over this style. They are
    described by an {e offset}, in pixels from the resting position.

    During these changes, the module sets the CSS properties [transform],
    [transition] and [will-change] in the inline style of the element. Then it
    restores the first two, and removes [will-change].

    The functions below exist on the client only. *)

[%%client.start]

val create : transform:(float -> string) -> #Dom_html.element Js.t -> t
(** [create ~transform elt]: [transform offset] is the value of the CSS
    property [transform] that puts [elt] at [offset] from its current resting
    position. Between two offsets, the browser interpolates the values: if it is
    not a translation proportional to [offset], the element jumps when the user
    catches it during an animation. *)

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
    follow the finger: a change after that does not interrupt the swipe.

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
val threshold : float

val dispatch_event :
     ev:Dom_html.touchEvent Js.t
  -> Dom_html.element Js.t
  -> string
  -> float
  -> float
  -> unit
