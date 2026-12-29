# Module `Ot.Lib`

```ocaml
val in_ancestors : 
  elt:Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t ->
  ancestor:Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t ->
  bool
```
```ocaml
val onloads : (unit -> unit) -> unit
```
```ocaml
val onresizes : 
  (Js_of_ocaml.Dom_html.event Js_of_ocaml.Js.t -> unit Lwt.t -> unit Lwt.t) ->
  unit Lwt.t
```
NOTE: be careful when using the functions `onresizes`, `window_scroll`, and `window_scrolls`. They may be called before the new document is displayed (and thus the new window is there) and therefore may be attached to the window that is about to be replaced. In most use-cases you should have a line as follows before: `let%lwt () = Ot.Nodeready.nodeready @@ To_dom.of_element some_elt in`.

```ocaml
val window_scroll : 
  ?use_capture:bool ->
  unit ->
  Js_of_ocaml.Dom_html.event Js_of_ocaml.Js.t Lwt.t
```
```ocaml
val window_scrolls : 
  ?ios_html_scroll_hack:bool ->
  ?use_capture:bool ->
  (Js_of_ocaml.Dom_html.event Js_of_ocaml.Js.t -> unit Lwt.t -> unit Lwt.t) ->
  unit Lwt.t
```
If `ios_html_scroll_hack` then listen on window \+ html \+ body instead of only window. On iOS (8 and 9\), in WkWebView and in Safari, some CSS properties (e.g. `html{overflow:scroll; -webkit-overflow-scrolling: touch;}`) may move the scroll event from window to html or to body. For instance, with (ON) or without (OFF) the following CSS: `html{overflow:scroll;-webkit-overflow-scrolling: touch;}` we may observe this:

```ocaml
     | capture | elements receiving the scroll events
-----+---------+-------------------------------------
OFF  |    true | window
-----+---------+-------------------------------------
OFF  |   false | window
-----+---------+-------------------------------------
ON   |    true | window + html + body
-----+---------+-------------------------------------
ON   |   false | body
-----------------------------------------------------
```
(Also, note that pure JavaScript "onscroll" attribute might be broken when ON.) It's useful to listen on html even if it's only relevant when ON \+ capture=true, because we probably want, when capture=true, to capture the event as early as possible.

```ocaml
val click_outside : 
  ?use_capture:bool ->
  ?inside:Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t ->
  Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t ->
  Js_of_ocaml.Dom_html.mouseEvent Js_of_ocaml.Js.t Lwt.t
```
`click_outside e` returns when user clicks outside element `e`. Will only catch clicks inside the element given as optional parameter `?inside` (default is `Dom_html.document##.body`).

```ocaml
type moves
```
The successive moves of an element, when a move can replace another one before its end

```ocaml
type move
```
One of these moves

```ocaml
val moves : 
  property:string ->
  Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t ->
  moves
```
For an element moved by CSS transitions of `property`

```ocaml
val new_move : moves -> move
```
To call when a move begins: it replaces the current one

```ocaml
val interrupt_move : moves -> unit
```
To call when something else, such as a swipe, interrupts the current move

```ocaml
val at_move_end : move -> (unit -> unit) -> unit
```
`at_move_end move f` calls `f` at the end of the CSS transition of the element itself (not of its descendants), unless this move was replaced or interrupted before. Call it just after the change of style.

`f` is called at once if no transition runs, for example if the change does not modify the computed style, and also if the transition is cancelled because the element is hidden or removed from the page.

```ocaml
module List : sig ... end
```
