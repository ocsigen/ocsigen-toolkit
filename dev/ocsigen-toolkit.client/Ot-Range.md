# Module `Ot.Range`

### Range selection widget

The user chooses a value in a list, with two buttons. After the last value, the widget goes back to the first one. The buttons do not work with the keyboard.

[Live demo of Ot.Range](../../../demo/index.html#range)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#range), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/range.css).

```ocaml
open Eliom.Content.Html

let days =
  [| "Monday"
   ; "Tuesday"
   ; "Wednesday"
   ; "Thursday"
   ; "Friday"
   ; "Saturday"
   ; "Sunday"
  |]

let demo () =
  let range, day =
    Ot.Range.make ~txt_up:"▲" ~txt_down:"▼" ~f:(Array.get days)
      (Array.length days)
  in
  [ range
  ; F.p
      [F.txt "See you on "; R.txt (React.S.map (Array.get days) day); F.txt "."]
  ]
```
The toolkit has no style sheet for this widget: start from the one of the demo.

```ocaml
val make : 
  ?txt_up:string ->
  ?txt_down:string ->
  ?f:(int -> string) ->
  ?lb:int ->
  int ->
  [> `Div ] Eliom.Content.Html.elt * int Eliom.Shared.React.S.t
```
`make ?txt_up ?txt_down ~f ~lb ub` produces a widget for picking one of the values in `[lb, ub)` via "up" and "down" buttons marked with the text `txt_up` and `txt_down`. `f i` provides the text displayed for the `i`\-th value, for `i` in `[lb, ub)`.
