# Module `Ot.Swipe`

Elements moved with a finger.

[`bind`](./#val-bind) is enough for an element that the user can move between two limits. The other functions, on the client only, are what the widgets of the toolkit ([`Carousel`](./Ot-Carousel.md), [`Drawer`](./Ot-Drawer.md), [`Tongue`](./Ot-Tongue.md)...) are made of. Use them to write your own ones.

The element follows the finger, then goes to its final position with an animation that starts at the speed of the finger. The browser runs this animation outside of the main thread, so it stays smooth while the program is busy. The user can catch the element during the animation.

**Nested elements.** If several nested elements can move along the axis of the swipe, the innermost one moves first. When it reaches its limit, the next one takes the rest of the move, and gives it back if the finger comes back.

```ocaml
type axis = [ 
  | `X
  | `Y
 ]
```
```ocaml
val bind : 
  ?axis:axis ->
  ?mouse:bool ->
  ?transition_duration:float ->
  ?min:(unit -> float) Eliom.Client_value.t ->
  ?max:(unit -> float) Eliom.Client_value.t ->
  compute_final_pos:(velocity:float -> float -> float) Eliom.Client_value.t ->
  ?onstart:(float -> unit) Eliom.Client_value.t ->
  ?onmove:(float -> unit) Eliom.Client_value.t ->
  ?onend:(float -> unit) Eliom.Client_value.t ->
  Html_types.div_content Eliom.Content.Html.elt ->
  (?duration:float -> float -> unit) Eliom.Client_value.t
```
`bind ~compute_final_pos elt` makes `elt` movable with a finger, along the horizontal axis by default. Positions are in pixels, from the place of the element in the page. It returns a function that moves the element to a position. Use `~duration:0.` to move it without animation.

`compute_final_pos ~velocity pos` is the final position of an element released at position `pos`, with a speed of `velocity` pixels per second. Use `(fun ~velocity:_ pos -> pos)` if you want it to stay where it was released.

`min` and `max` limit the move of the finger.

`onstart`, `onmove` and `onend` are called with the position when the element starts to follow the finger, at each move, and with the final position when it is released. They are not called for a touch that does not move the element. `onend` is not called if the program moves the element during the swipe.

`transition_duration` is the maximum duration of the animation, in seconds (0.3 by default). It is shorter after a fast swipe.

See `gesture` for `mouse`.

The element has class `ot-swiping` from the beginning of the swipe to the end of the animation. The module sets the CSS property `transform` of the element: do not use it for something else.

### Writing a widget

```ocaml
type t
```
An element that a finger or the program moves along an axis.

The *resting position* of the element is the one that its style gives (classes, style sheets, inline style): the widget decides it, as usual. The swipes and the animations are temporary changes over this style. They are described by an *offset*, in pixels from the resting position.

During these changes, the module sets the CSS properties `transform`, `transition` and `will-change` in the inline style of the element. Then it restores the first two, and removes `will-change`.

The functions below exist on the client only.
