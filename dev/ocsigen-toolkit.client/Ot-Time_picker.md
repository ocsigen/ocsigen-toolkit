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
  unit ->
  [> `Div ] Eliom.Content.Html.elt
  * (int * int) Eliom.Shared.React.S.t
  * (unit -> unit) Eliom.Client_value.t
```
`make ?action ?round_5 ?h24 ()` produces a clock-style time picker for hours and minutes. The user is first asked to pick hours, then minutes with a separate clock.

If `action` is provided, it is called when a new time is available.

`init` (if provided) is the default displayed time.

`update` is a React event that can be used to trigger updates from outside.

If `round_5` is true (default: false), the output for the minutes is rounded to multiples of 5\.

If `h24` is true (default: true), a 24-hour hour picker is used.

The first part of the output is the clock. The second part of the output is a reactive signal `(h, m)` where `h` are the hours and `m` the minutes that the user picked. The third part of the output is a function that can be called to go back to hours selection.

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
