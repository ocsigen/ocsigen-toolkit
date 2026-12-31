# Module `Ot.Spinner`

### Spinner widget

An animation, displayed while a promise computes some content, and then replaced with this content. If the promise fails, the widget shows an error.

[Live demo of Ot.Spinner](../../../demo/index.html#spinner)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#spinner)

This demo uses `with_spinner_no_lwt`, which returns the element immediately. It exists only in the browser. In shared code, use [`with_spinner`](./#val-with_spinner): on the server, it waits for the content, and the page has no spinner.

```ocaml
open Js_of_ocaml
open Eliom.Content.Html
open Lwt.Syntax

let slow_content () =
  let* () = Js_of_ocaml_lwt.Lwt_js.sleep 2. in
  Lwt.return [F.p [F.txt "Here is the content."]]

let failure () =
  let* () = Js_of_ocaml_lwt.Lwt_js.sleep 2. in
  Lwt.fail_with "no network"

(* The details are for the console, not for the user *)
let show_error exn =
  Console.console##error (Js.string (Printexc.to_string exn));
  [F.p [F.txt "It does not work. Try again later."]]

let demo () =
  let result = D.div [] in
  let load content _ =
    Manip.replaceChildren result
      [Ot.Spinner.with_spinner_no_lwt ~fail:show_error (content ())]
  in
  [ F.button ~a:[F.a_onclick (load slow_content)] [F.txt "Load"]
  ; F.button ~a:[F.a_onclick (load failure)] [F.txt "Load with an error"]
  ; result
  ]
```
The spinner needs `ot_spinner.css` and `ot_icons.css`.

```ocaml
val with_spinner : 
  ?a:[< Html_types.div_attrib ] Eliom.Content.Html.attrib list ->
  ?spinner:[< Html_types.div_content ] Eliom.Content.Html.elt list ->
  ?fail:(exn -> [< Html_types.div_content ] Eliom.Content.Html.elt list Lwt.t) ->
  [< Html_types.div_content ] Eliom.Content.Html.elt list Lwt.t ->
  [> `Div ] Eliom.Content.Html.elt Lwt.t
```
On client side, `with_spinner th` returns immediately a spinner while Lwt thread `th` is not finished, that will automatically be replaced by the result of `th` when finished.

On server side, it will wait for `th` to be finished before returning its result (and never display a spinner).

If you want the spinner on both sides, you can use `with_spinner_no_lwt` and `Eliom.Content.Html.C.node`.

Function `fail` will be used to display block in case an exception is raised.

Use optional argument `spinner` on client side to customize the spinner. By default it is a `div` element with classes `ot-icon-spinner` and `ot-icon-animation-spinning`. (see default stylesheet).
