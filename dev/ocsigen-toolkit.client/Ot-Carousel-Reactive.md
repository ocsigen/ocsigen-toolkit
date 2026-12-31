# Module `Carousel.Reactive`

Carousel whose pages can change while it is used: the user closes one of them, new ones arrive... The functions are the same as above, with a reactive list instead of a list. [`previous`](./Ot-Carousel.md#val-previous) is the same for both.

For example, with a function `make_page` that creates a page from its data:

```ocaml
  let module RList = Eliom.Shared.ReactiveData.RList in
  let data, handle = RList.create ["First"; "Second"; "Third"] in
  let update, change = ... in
  let {Ot.Carousel.elt; pos; vis_elts; _} =
    Ot.Carousel.Reactive.make ~update (RList.map [%shared make_page] data)
  in
  let length =
    Eliom.Shared.React.S.map [%shared List.length] (RList.signal data)
  in
  let bullets =
    Ot.Carousel.Reactive.bullets ~change ~pos ~length ~size:vis_elts ()
  in
```
Then, in the client program, `ReactiveData.RList.remove 1 ~%handle` removes the second page, and `ReactiveData.RList.snoc "Fourth" ~%handle` adds one at the end.

The current page stays the same, even during a swipe or an animation: `pos` changes if a page is added or removed before it. It does not move on the screen, and the other pages slide to their new place. If it is removed, the next page takes its place, or the previous one if it was the last.

It is different at the end of the list, if several pages are visible. There is never an empty space after the last page: if one of the last ones is removed, the previous ones come back on the screen. With pages of variable size, the current page can also slide to its place when a page is added after the last one.

`pos` and `vis_elts` change at the same time as the list, in the same step of React: a signal that depends on both never sees the position of a page that does not exist (if the list is not empty). An event ``Goto` goes to the page that had this position when it was sent, even if the list changes just after.

Change the list with `RList.insert`, `RList.remove`, `RList.update` and `RList.move`. The other ways can create new pages for elements that were already in the list: `RList.set`, if the list is the result of `RList.map`, and `RList.from_signal`, if an element moves or is not physically the same as before.

Some limits come from React:

- Do not change the list in a function that React calls when `pos` changes, for example with `React.S.map`. Do it after the step, for example after `Lwt.pause ()`.
- The function given to `RList.map` must not use a reactive class or a reactive node that depends on the signals of the carousel: they have no value yet when the element is created. To change the style of the visible pages, use their class `"ot-active"` in the style sheet.
- Do not create these widgets during the step in which the list changes, for example in a reactive node that depends on the length of the list.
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
  [< Html_types.div_content ] Eliom.Content.Html.elt
    Eliom.Shared.ReactiveData.RList.t ->
  [> `Div ] t
```
Same as [`make`](./#val-make). There is no `?make_transform` nor `?make_page_attribute`, because the number of a page can change. With `~page_size:`Variable`, a page has the size of its content.

```ocaml
val ribbon : 
  ?a:[< Html_types.ul_attrib ] Eliom.Content.Html.attrib list ->
  change:([ `Goto of int | `Next | `Prev ] -> unit) Eliom.Client_value.t ->
  pos:int Eliom.Shared.React.S.t ->
  ?size:int Eliom.Shared.React.S.t ->
  ?initial_gap:int ->
  ?transition_duration:float ->
  ?cursor:float React.S.t Eliom.Client_value.t ->
  [< Html_types.li_content_fun ] Eliom.Content.Html.elt list
    Eliom.Shared.ReactiveData.RList.t ->
  [> `Div ] Eliom.Content.Html.elt
```
Same as [`ribbon`](./#val-ribbon). The list of titles must change at the same time as the list of pages: use `RList.map` on the same list for both.

```ocaml
val bullets : 
  ?a:[< Html_types.ul_attrib ] Eliom.Content.Html.attrib list ->
  change:([ `Goto of int | `Next | `Prev ] -> unit) Eliom.Client_value.t ->
  pos:int Eliom.Shared.React.S.t ->
  length:int Eliom.Shared.React.S.t ->
  ?size:int Eliom.Shared.React.S.t ->
  unit ->
  [> `Ul ] Eliom.Content.Html.elt
```
Same as [`bullets`](./#val-bullets), without `?attributes` nor `?content`.

```ocaml
val next : 
  ?a:[< Html_types.button_attrib ] Eliom.Content.Html.attrib list ->
  change:([> `Next | `Goto of int ] -> unit) Eliom.Client_value.t ->
  ?offset:int Eliom.Shared.React.S.t ->
  ?loop:bool ->
  pos:int Eliom.Shared.React.S.t ->
  vis_elts:int Eliom.Shared.React.S.t ->
  length:int Eliom.Shared.React.S.t ->
  Html_types.button_content Eliom.Content.Html.elt list ->
  [> `Button ] Eliom.Content.Html.elt
```
Same as [`next`](./#val-next).
