# Module `Ot.Toggle`

### Binary toggle widget

A switch between two positions. [`make`](./#val-make) returns the element and its state, a React signal: the rest of the page can follow it. With the keyboard, Tab goes to the current position, and the arrows change it.

[Live demo of Ot.Toggle](../../../demo/index.html#toggle)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#toggle), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/toggle.css).

```ocaml
open Eliom.Content.Html

let demo () =
  let toggle, on =
    Ot.Toggle.make ~up_txt:"On" ~down_txt:"Off" ~label:"Light" ()
  in
  let state = React.S.map (fun on -> if on then "on" else "off") on in
  [toggle; F.p [F.txt "The light is "; R.txt state; F.txt "."]]
```
The style of the toggle is in `ot_datetime.css`, with the time picker. The text of the inactive position is white, for a dark background. On a light one, choose another color, as the demo does.

```ocaml
val make : 
  ?init_up:bool ->
  ?up_txt:string ->
  ?down_txt:string ->
  ?label:string ->
  ?update:bool React.E.t Eliom.Client_value.t ->
  unit ->
  [> `Div ] Eliom.Content.Html.elt * bool Eliom.Shared.React.S.t
```
`make ?init_up ?up_txt ?down_txt ?label ()` produces a binary toggle. If `init_up` is true, the toggle is originally up (default: down). The buttons for the "up" and "down" positions are marked with `up_txt` and `down_txt`. `label` is the name of the toggle for screen readers: what the user chooses between these two positions. The event `update` changes the position from the program. The first part of the output is the toggle, and the second part is a Boolean reactive signal, where true means "up".
