# Module `Ot.Time_picker`

### Time picker

A clock to choose the hours, then the minutes.

[Live demo of Ot.Time_picker](../../../demo/index.html#time-picker)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#time-picker)

```ocaml
open Eliom.Content.Html

let string_of_time (hours, minutes) = Printf.sprintf "%02d:%02d" hours minutes

let demo () =
  let clock, time, back_to_hours =
    Ot.Time_picker.make ~init:(10, 30) ~round_5:true ()
  in
  [ clock
  ; F.button
      ~a:[F.a_onclick (fun _ -> back_to_hours ())]
      [F.txt "Change the hour"]
  ; F.p [F.txt "See you at "; R.txt (React.S.map string_of_time time); F.txt "."]
  ]
```
The style of the clock is in `ot_datetime.css`, with the calendar and the toggle.

```ocaml
val make : 
  ?action:((int * int) -> unit Lwt.t) Eliom.Client_value.t ->
  ?init:(int * int) ->
  ?update:(int * int) React.E.t Eliom.Client_value.t ->
  ?round_5:bool ->
  ?h24:bool ->
  ?vibrate:bool ->
  ?labels:(string * string) ->
  unit ->
  [> `Div ] Eliom.Content.Html.elt
  * (int * int) Eliom.Shared.React.S.t
  * (unit -> unit) Eliom.Client_value.t
```
`make ?action ?round_5 ?h24 ()` produces a clock-style time picker for hours and minutes. The user is first asked to pick hours, then minutes with a separate clock. The clock follows the finger or the mouse, and the value is chosen when it is released.

If `action` is provided, it is called each time the user has chosen the minutes.

`init` (if provided) is the default displayed time.

`update` is a React event that can be used to trigger updates from outside.

If `round_5` is true (default: false), the minutes are always multiples of 5: a click on the clock chooses the nearest one, and `init` and the values of `update` are rounded to the nearest one of the same day (10:58 becomes 11:00, but 23:58 becomes 23:55). Otherwise the user can choose any minute.

If `h24` is true (default: true), a 24-hour hour picker is used.

If `vibrate` is true (default: true), the device vibrates a little when a finger touches the clock, then each time the value changes under it, if the browser can do it (Chrome on Android can, Safari and Firefox cannot).

With the keyboard, the arrows change the value and Enter goes from the hours to the minutes, then calls `action`. `labels` are the names of the hours and of the minutes for screen readers and tooltips (default: `("Hours", "Minutes")`).

The first part of the output is the clock. The second part of the output is a reactive signal `(h, m)` where `h` are the hours and `m` the minutes that the user picked. The third part of the output is a function that can be called to go back to hours selection.

To change the colors, set these CSS variables on the clock or on one of its parents: `--ot-tp-accent` (hand and selected digits), `--ot-tp-on-accent` (selected number of the clock), `--ot-tp-accent-light` (background of the selected digits), `--ot-tp-surface` (clock, other digits) and `--ot-tp-text`.

```ocaml
val make_hours_minutes_seq : 
  ?action:((int * int) -> unit Lwt.t) Eliom.Client_value.t ->
  ?init:(int * int) ->
  ?update:(int * int) React.E.t Eliom.Client_value.t ->
  ?round_5:bool ->
  ?h24:bool ->
  unit ->
  [> `Div ] Eliom.Content.Html.elt
  * (int * int) Eliom.Shared.React.S.t
  * (unit -> unit) Eliom.Client_value.t
```
Alias of `make`. Deprecated.
