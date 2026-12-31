# Module `Ot.Carousel`

### Carousel

This is a widget containing blocks. One or several blocks are displayed at a time, depending on the size of the carousel. User can display the next/previous items by pressing buttons, by swiping on touch screens, or by pressing arrow keys.

It is possible to put a carousel inside another carousel.

A carousel can be horizontal or vertical.

This module also defines two other widgets related to the carousel:

- bullets displays the current position in the carousel (as a set of bullets),
- ribbon: display a swipeable horizontal menu to navigate the carousel.
You can use all these widgets in client or server OCaml side programs. They need the style sheet `ot_carousel.css`, loaded before yours.

Here are some examples.

#### Buttons and bullets

The buttons and the bullets are separate widgets, to place where you want. They follow the position of the carousel, the signal `pos`, and move it through a React event. The arrow keys move it too: click in the demo first.

[Live demo of Ot.Carousel with buttons and bullets](../../../demo/index.html#carousel)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#carousel), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/carousel.css).

```ocaml
open Eliom.Content.Html

let page color =
  F.div ~a:[F.a_style ("background-color: " ^ color)] [F.txt color]

let demo () =
  let pages = List.map page ["firebrick"; "darkgreen"; "steelblue"; "indigo"] in
  let length = List.length pages in
  (* [change] moves the carousel, through the event [update] *)
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; vis_elts; _} =
    Ot.Carousel.make ~a:[F.a_class ["demo-carousel"]] ~update pages
  in
  let box =
    D.div
      ~a:[D.a_role ["group"]; D.a_aria "label" ["Colors"]; D.a_tabindex 0]
      [ elt
      ; F.div
          ~a:[F.a_class ["demo-carousel-controls"]]
          [ Ot.Carousel.previous
              ~a:[F.a_aria "label" ["Previous"]]
              ~change ~pos []
          ; Ot.Carousel.bullets ~change ~pos ~length ~size:vis_elts ()
          ; Ot.Carousel.next
              ~a:[F.a_aria "label" ["Next"]]
              ~change ~pos ~vis_elts ~length []
          ]
      ]
  in
  (* The arrow keys work when the focus is in the box *)
  Lwt.async (fun () -> Ot.Carousel.bind_arrow_keys ~change (To_dom.of_div box));
  [box]
```
By default a carousel is 200 pixels wide and 150 pixels high. The style sheet of the demo changes this size, lays out the controls, and draws the arrows. The bullets are white: they need a dark background.

#### Pages of different sizes

By default, all the pages have the same size: the one of the carousel, unless you change it in CSS. With `~page_size:`Variable`, each page has the size of its content, or the one that you give in CSS: see [`make`](./#val-make). If the pages do not all fit in the carousel, the last one stops at its end, without empty space after it.

[Live demo of Ot.Carousel with pages of different sizes](../../../demo/index.html#carousel-sizes)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#carousel-sizes). It uses the style sheet of the first demo.

```ocaml
open Eliom.Content.Html

let photos =
  [ "Landscape", 250, "darkgreen"
  ; "Portrait", 110, "firebrick"
  ; "Square", 170, "steelblue"
  ; "Portrait", 110, "indigo"
  ; "Panorama", 320, "teal"
  ; "Square", 170, "sienna"
  ; "Landscape", 250, "darkslategray"
  ]

let page (name, width, color) =
  let style = Printf.sprintf "width: %dpx; background-color: %s" width color in
  F.div ~a:[F.a_style style] [F.txt name]

let demo () =
  let length = List.length photos in
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; vis_elts; _} =
    Ot.Carousel.make
      ~a:[F.a_class ["demo-carousel"]]
      ~page_size:`Variable ~update (List.map page photos)
  in
  [ elt
  ; F.div
      ~a:[F.a_class ["demo-carousel-controls"]]
      [ Ot.Carousel.previous ~a:[F.a_aria "label" ["Previous"]] ~change ~pos []
      ; Ot.Carousel.bullets ~change ~pos ~length ~size:vis_elts ()
      ; Ot.Carousel.next
          ~a:[F.a_aria "label" ["Next"]]
          ~change ~pos ~vis_elts ~length []
      ]
  ]
```

#### A list of pages that changes

[`Reactive`](./Ot-Carousel-Reactive.md) takes a reactive list of pages. You can add and remove pages, even during a swipe. The current page stays the same: in the demo, add a page before it and look at the bullets. If you remove the current page, the next one takes its place, or the previous one at the end of the list.

[Live demo of Ot.Carousel.Reactive](../../../demo/index.html#carousel-reactive)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#carousel-reactive). It uses the style sheet of the first demo.

The bullets and the button to go to the next page also come from this module, because they depend on the number of pages.

```ocaml
open Eliom.Content.Html
module RList = ReactiveData.RList

let colors = [|"firebrick"; "darkgreen"; "steelblue"; "indigo"|]

let page number =
  let color = colors.(number mod Array.length colors) in
  F.div
    ~a:[F.a_style ("background-color: " ^ color)]
    [F.txt (Printf.sprintf "Page %d" number)]

let demo () =
  let numbers, handle = RList.create [1; 2; 3] in
  let length = React.S.map List.length (RList.signal numbers) in
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; vis_elts; _} =
    Ot.Carousel.Reactive.make
      ~a:[F.a_class ["demo-carousel"]]
      ~update (RList.map page numbers)
  in
  (* The buttons only change the list *)
  let last = ref 3 in
  let add insert = incr last; insert !last handle in
  let remove () =
    if RList.value numbers <> [] then RList.remove (React.S.value pos) handle
  in
  let button label action =
    F.button ~a:[F.a_onclick (fun _ -> action ())] [F.txt label]
  in
  [ elt
  ; F.div
      ~a:[F.a_class ["demo-carousel-controls"]]
      [ Ot.Carousel.previous ~a:[F.a_aria "label" ["Previous"]] ~change ~pos []
      ; Ot.Carousel.Reactive.bullets ~change ~pos ~length ~size:vis_elts ()
      ; Ot.Carousel.Reactive.next
          ~a:[F.a_aria "label" ["Next"]]
          ~change ~pos ~vis_elts ~length []
      ]
  ; F.p
      [ button "Add first" (fun () -> add RList.cons)
      ; button "Add last" (fun () -> add RList.snoc)
      ; button "Remove" remove
      ]
  ]
```

#### Tabs

[`ribbon`](./#val-ribbon) displays the titles of the pages, with a cursor that follows the finger during a swipe. With the parameter `full_height`, and `height: auto` in the style sheet, the pages have no scroll bar of their own: the window scrolls, and each tab keeps its position. The arrow keys work here, as in the first demo.

[Live demo of Ot.Carousel with tabs](../../../demo/index.html#carousel-tabs)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#carousel-tabs), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/carousel_tabs.css).

```ocaml
open Eliom.Content.Html

let tabs =
  [ ( "Ingredients"
    , [ "250 g of flour"
      ; "4 eggs"
      ; "50 cl of milk"
      ; "50 g of melted butter"
      ; "A pinch of salt"
      ] )
  ; ( "Recipe"
    , [ "Mix the flour and the salt, and make a well in the middle."
      ; "Break the eggs into the well, and mix from the middle."
      ; "Pour the milk little by little while mixing, to avoid lumps."
      ; "Add the melted butter, and let the batter rest for one hour."
      ; "Pour a small ladle of batter in a hot pan, and spread it."
      ; "Turn the crêpe over when its edge is golden."
      ] )
  ; "Advice", ["The first crêpe is always a failure. Eat it anyway."]
  ]

let page lines = F.div (List.map (fun line -> F.p [F.txt line]) lines)

let demo () =
  let titles = List.map (fun (title, _) -> [F.txt title]) tabs in
  let pages = List.map (fun (_, lines) -> page lines) tabs in
  let update, change = React.E.create () in
  let header = D.div ~a:[D.a_class ["demo-tabs-header"]] [] in
  let header_bottom () =
    int_of_float (Ot.Size.client_bottom (To_dom.of_div header))
  in
  (* The window scrolls, not the pages: each tab keeps its own position *)
  let {Ot.Carousel.elt; pos; swipe_pos; _} =
    Ot.Carousel.make ~update ~full_height:(`Header header_bottom) pages
  in
  Manip.appendChild header
    (Ot.Carousel.ribbon ~change ~pos ~cursor:swipe_pos titles);
  let box =
    D.div
      ~a:
        [ D.a_class ["demo-tabs"]
        ; D.a_role ["group"]
        ; D.a_aria "label" ["Pancakes"]
        ; D.a_tabindex 0
        ]
      [header; elt]
  in
  Lwt.async (fun () -> Ot.Carousel.bind_arrow_keys ~change (To_dom.of_div box));
  [box]
```

#### Wheel

[`wheel`](./#val-wheel) puts the blocks on a cylinder, for example to choose a date or a time. Turn it with the buttons, or with a finger on a touch screen. With `~loop:true`, the first block comes after the last one: here, midnight comes after 23:00. Give it to the buttons too, otherwise their arrows disappear at the two ends of the list.

[Live demo of Ot.Carousel, wheel](../../../demo/index.html#carousel-wheel)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#carousel-wheel), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/carousel_wheel.css).

```ocaml
open Eliom.Content.Html

let hours = List.init 24 (Printf.sprintf "%02d:00")

let demo () =
  let faces = List.map (fun hour -> F.div [F.txt hour]) hours in
  let update, change = React.E.create () in
  let wheel, pos, _ = Ot.Carousel.wheel ~loop:true ~update ~position:10 faces in
  let hour = React.S.map (List.nth hours) pos in
  [ F.div
      ~a:[F.a_class ["demo-wheel"]]
      [ wheel
      ; F.div
          [ Ot.Carousel.previous
              ~a:[F.a_aria "label" ["Earlier"]]
              ~loop:true ~change ~pos []
          ; Ot.Carousel.next
              ~a:[F.a_aria "label" ["Later"]]
              ~loop:true ~change ~pos ~vis_elts:(React.S.const 1)
              ~length:(List.length hours) []
          ]
      ]
  ; F.p [F.txt "See you at "; R.txt hour; F.txt "."]
  ]
```

### Reference

```ocaml
type 'a t = {
  elt : 'a Eliom.Content.Html.elt;
  pos : int Eliom.Shared.React.S.t;
  pos_post : int Eliom.Shared.React.S.t;
  vis_elts : int Eliom.Shared.React.S.t;
  swipe_pos : float React.S.t Eliom.Client_value.t;
}
```
see `make`

```ocaml
val make : 
  ?a:[< Html_types.div_attrib ] Eliom.Content.Html.attrib list ->
  ?vertical:bool ->
  ?position:int ->
  ?transition_duration:float ->
  ?inertia:float ->
  ?swipeable:bool ->
  ?allow_overswipe:bool ->
  ?update:[ `Goto of int | `Next | `Prev ] React.event Eliom.Client_value.t ->
  ?disabled:bool Eliom.Shared.React.S.t ->
  ?full_height:
    [ `No | `No_header | `Header of (unit -> int) Eliom.Client_value.t ] ->
  ?page_size:[ `Equal | `Variable ] ->
  ?make_transform:
    (vertical:bool -> ?delta:int -> int -> string) Eliom.Shared.Value.t ->
  ?make_page_attribute:
    (vertical:bool ->
      int ->
      Html_types.div_attrib Eliom.Content.Html.D.attrib list)
      Eliom.Shared.Value.t ->
  [< Html_types.div_content ] Eliom.Content.Html.elt list ->
  [> `Div ] t
```
Creates a carousel from the elements of a list. `?position` is the initial position (default 0\). `?update` is a react event you can use to command the carousel from outside. `?disabled` is always `false` by default. When `true`, it is not possible to change carousel position. `?transition_duration` is the maximum duration of the transition, in seconds. Default is 0\.6. It is shorter after a fast swipe. `?inertia` makes it possible to reduce (or increase) inertia. Default is `1.0`. No inertia is `0.0`. Set `?swipeable` to `false` if you want to disable swiping. `?allow_overswipe` is `false` by default. It `true`, it is possible to swipe before first page and after last page.

Use optional parameter `?full_height` if you don't want scroll bars in carousel pages. Carousel will expand as necessary in the page, and swiping to another page will automatically update the scroll position of the whole page. Use this for example if you want a page with several tabs. ``No_header` means that the top of the screen will be used for the default position. Use ``Header f` if you want to add some extra space for a header (for example a tabbar). `f` is the function which returns the height of this header.

By default (`~page_size:`Equal`), all the pages have the size of the page container (which has class `ot-car2`): the width of the carousel, unless you change it in CSS. With `~page_size:`Variable`, each page has the size of its content, or the one that you give in CSS with property `flex-basis` of the page (class `ot-carpage`, see `?make_page_attribute`). It can be a percentage of the page container, and cannot be more than 100%. When the carousel is at a position, the page is at the beginning of the page container, except for the last pages: the last one is at the end, without empty space after it. So the last position can be less than the number of pages minus 1: `pos` never goes beyond, even if you ask for a page after it. A page that is not displayed (`display: none`) takes no place, but it still has a position. If the size of a page or of the carousel changes, the current page stays at its place. Give the pages a size that does not depend on what is not loaded yet, such as images: otherwise they are all visible at the beginning, and the only position is 0 until they are loaded. It must not depend on class `ot-active` either: the number of visible pages depends on the sizes, so they could change endlessly. If the page is generated by the server with one of the last positions, the empty space after the last page is visible until the client program starts. `Invalid_argument` is raised if you also give `?make_transform`.

Optional parameter `?make_transform` makes it possible to customize the transformation applied to the carousel when it moves. The default is a translation, but you may want for example a rotation for a circular carousel. Function `make_transform` takes `~vertical` (whether the carousel is vertical or horizontal), the current move (`?delta`, in pixels) if the carousel is currently being dragged using fingers on touch screens, and the current position (before starting moving the carousel if it is currently being dragged). It must return the CSS value of the `transform` property for the page container (which has class `ot-car2`).

Optional parameter `?make_page_attribute` allows to add html attributes to each page of the carousel. It takes the page number as parameter.

Function `make` returns a value of type `t` that contains:

- the HTML element `elt`,
- the current position `pos` (as a react signal),
- the current position `pos_post` which is updated after the tab change is completed (not if another change or a swipe replaces it before)
- the number of fully visible elements `vis_elts`, at least 1\. It is more than 1 if element width (`div.ot-car2`) is set, in CSS, to a value smaller than carousel width (for example 50% or 33\.33%). With pages of variable size, it depends on the position: do not use it as `~offset` of [`previous`](./#val-previous), which could skip pages without displaying them.
- the current swipe position. Value \-1.0 corresponds to previous page, and \+1.0 to next page, whatever their size.
```ocaml
val make_lazy : 
  ?a:[< Html_types.div_attrib ] Eliom.Content.Html.attrib list ->
  ?vertical:bool ->
  ?position:int ->
  ?transition_duration:float ->
  ?inertia:float ->
  ?swipeable:bool ->
  ?allow_overswipe:bool ->
  ?update:[ `Goto of int | `Next | `Prev ] React.event Eliom.Client_value.t ->
  ?disabled:bool Eliom.Shared.React.S.t ->
  ?full_height:
    [ `No | `No_header | `Header of (unit -> int) Eliom.Client_value.t ] ->
  ?page_size:[ `Equal | `Variable ] ->
  ?make_transform:
    (vertical:bool -> ?delta:int -> int -> string) Eliom.Shared.Value.t ->
  ?make_page_attribute:
    (vertical:bool ->
      int ->
      Html_types.div_attrib Eliom.Content.Html.D.attrib list)
      Eliom.Shared.Value.t ->
  ?spinner:(unit -> Html_types.div_content Eliom.Content.Html.elt) ->
  (unit ->
    [< Html_types.div_content ] Eliom.Content.Html.elt Lwt.t)
    Eliom.Shared.Value.t
    list ->
  [> `Div ] t Lwt.t
```
same as `make` except for the last argument. Instead of supplying the contents for each page directly, supply a for each page a shared content generator function. Contents will be generated and filled lazily, i.e. when a page is fully visible for the first time. The initial page (defined by `position` is directly generated on the server side (if `make_lazy` is invoked on the server). Parameter `?spinner` make it possible to customize the element that is displayed while page is loading. With `~page_size:`Variable`, the pages just before and just after the visible ones are loaded too, because they can be partly visible. Give the pages a size in CSS: if they only have the size of the spinner, many of them are visible, so they are loaded.

```ocaml
val wheel : 
  ?a:[< Html_types.div_attrib Class ] Eliom.Content.Html.attrib list ->
  ?vertical:bool ->
  ?position:int ->
  ?transition_duration:float ->
  ?inertia:float ->
  ?allow_overswipe:bool ->
  ?update:[ `Goto of int | `Next | `Prev ] React.event Eliom.Client_value.t ->
  ?disabled:bool Eliom.Shared.React.S.t ->
  ?loop:bool ->
  ?faces:int ->
  ?face_size:int ->
  [< Html_types.div_content ] Eliom.Content.Html.elt list ->
  [> `Div ] Eliom.Content.Html.elt
  * int Eliom.Shared.React.S.t
  * float React.S.t Eliom.Client_value.t
```
Carousel with 3D effect. The elements are displayed on the faces of a cylinder.

By default, the wheel stops at the first and last elements. The cylinder has one face for each element, and a quarter of a turn is empty, between the last element and the first one. If the list is short, more faces are empty: there are at least 12 faces.

If `loop` is true (`false` by default), the first element comes just after the last one, and the wheel turns without end. ``Goto` takes the shortest way from the current position. A wheel with fewer than 5 elements does not loop.

The size of the cylinder depends on the number of faces: the default style sheet leaves enough space around the wheel for about 35 faces. If the list is long, set a larger margin in your style sheet, or use `faces` to choose the number of faces (it is ignored if the wheel loops). If there are more elements than faces, or with `allow_overswipe`, the elements that are more than half a turn from the front of the wheel are hidden, with class `ot-hidden-wheel-face`.

The size of the faces (height for vertical carousel, width for horizontal) must be given as parameter `face_size` and must match the size given in the CSS (in pixel, default is 25\). This carousel is vertical by default.

Function `wheel` returns:

- the element,
- the current position (as a react signal),
- the current swipe position. Value \-1.0 corresponds to previous page, and \+1.0 to next page.
```ocaml
val bullets : 
  ?a:[< Html_types.ul_attrib ] Eliom.Content.Html.attrib list ->
  ?attributes:[< Html_types.li_attrib ] Eliom.Content.Html.attrib list list ->
  change:([ `Goto of int | `Next | `Prev ] -> unit) Eliom.Client_value.t ->
  pos:int Eliom.Shared.React.S.t ->
  length:int ->
  ?size:int Eliom.Shared.React.S.t ->
  ?content:[< Html_types.li_content_fun ] Eliom.Content.Html.elt list list ->
  unit ->
  [> `Ul ] Eliom.Content.Html.elt
```
List of bullets for carousel. Current page has class `"active"`. `pos` is a signal corresponding to current position. `change` is a function to change position of carousel. This is usually the function to trigger the event given as parameter to `make`. `length` must be exactly the number of elements in the carousel. Optional parameter `attributes` makes possible to give an HTML attribute to each bullet (for example a reactive class). Optional parameter `size` is the number of elements visible at the same time in the carousel (return by function `make`). Optional parameter `content` makes it possible to fill the bullets with Html elements.

```ocaml
val ribbon : 
  ?a:[< Html_types.ul_attrib ] Eliom.Content.Html.attrib list ->
  change:([ `Goto of int | `Next | `Prev ] -> unit) Eliom.Client_value.t ->
  pos:int Eliom.Shared.React.S.t ->
  ?size:int Eliom.Shared.React.S.t ->
  ?initial_gap:int ->
  ?transition_duration:float ->
  ?cursor:float React.S.t Eliom.Client_value.t ->
  [< Html_types.li_content_fun ] Eliom.Content.Html.elt list list ->
  [> `Div ] Eliom.Content.Html.elt
```
Menu (or tabs) for carousel. Current page has class `"active"`. `pos` is a signal corresponding to current position. `change` is a function to change position of carousel. This is usually the function to trigger the event given as parameter to `make`. Optional parameter `size` is the number of elements visible at the same time in the carousel (return by function `make`). Optional parameter `initial_gap` (default `0`) is the default gap on the left, in pixels. The last argument is the list of titles, for each carousel page, that will be included in `<li>` tags.

If `cursor` is present, an element is added below the ribbon to visualize the current position. It corresponds to the float signal returned by `make`.

```ocaml
val previous : 
  ?a:[< Html_types.button_attrib ] Eliom.Content.Html.attrib list ->
  change:([> `Prev | `Goto of int ] -> unit) Eliom.Client_value.t ->
  ?offset:int Eliom.Shared.React.S.t ->
  ?loop:bool ->
  pos:int Eliom.Shared.React.S.t ->
  Html_types.button_content Eliom.Content.Html.elt list ->
  [> `Button ] Eliom.Content.Html.elt
```
Button to go to the previous page (or more pages if `offset` is present). It has class `ot-blurred` on the first page, unless `loop` is true (`false` by default). Set `loop` to true for a [`wheel`](./#val-wheel) that loops. In this case, a large `offset` can turn it in the other direction, which is shorter.

```ocaml
val next : 
  ?a:[< Html_types.button_attrib ] Eliom.Content.Html.attrib list ->
  change:([> `Next | `Goto of int ] -> unit) Eliom.Client_value.t ->
  ?offset:int Eliom.Shared.React.S.t ->
  ?loop:bool ->
  pos:int Eliom.Shared.React.S.t ->
  vis_elts:int Eliom.Shared.React.S.t ->
  length:int ->
  Html_types.button_content Eliom.Content.Html.elt list ->
  [> `Button ] Eliom.Content.Html.elt
```
Button to go to the next page (or more pages if `offset` is present). It has class `ot-blurred` on the last page, unless `loop` is true (`false` by default). See [`previous`](./#val-previous) for `loop`.

```ocaml
module Reactive : sig ... end
```
Carousel whose pages can change while it is used: the user closes one of them, new ones arrive... The functions are the same as above, with a reactive list instead of a list. [`previous`](./#val-previous) is the same for both.

```ocaml
val bind_arrow_keys : 
  ?use_capture:bool ->
  ?vertical:bool ->
  change:([> `Goto of int | `Next | `Prev ] -> unit) ->
  Js_of_ocaml.Dom_html.eventTarget Js_of_ocaml.Js.t ->
  unit Lwt.t
```
Make the arrow keys pressed in the element call `change`: left (``Prev`) and right (``Next`), or up and down if `vertical` is `true` (default: `false`). The default action and the propagation of the event are then stopped. Nothing happens if the target of the event is an `<input>`, a `<textarea>`, a `<select>` or has attribute `contenteditable`, or if the default action is already prevented: a widget in the element, such as [`Ot.Calendar`](./Ot-Calendar.md), can use the arrow keys. This last case needs `use_capture` to be `false` (default). Nothing happens either if Alt, Ctrl or Meta is pressed: Alt+Left still goes back in the history of the browser.

Returns a thread that never stops until you call `Lwt.cancel` on it.

```ocaml
val set_default_fail : 
  (exn -> [< Html_types.div_content ] Eliom.Content.Html.elt) ->
  unit
```
Change the default function used to display error messages
