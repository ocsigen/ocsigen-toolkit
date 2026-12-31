# Module `Ot.Popup`

### Popup widget

A window over the page, with an optional button to close it. The page behind does not scroll in the meantime. A popup can also ask a question: the answer is a promise, so the code that needs it is written in sequence.

[Live demo of Ot.Popup](../../../demo/index.html#popup)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#popup), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/popup.css).

```ocaml
open Eliom.Content.Html
open Lwt.Syntax

let open_popup () =
  let* _ =
    Ot.Popup.popup
      ~close_button:[F.txt "×"]
      ~close_on_background_click:true
      (fun close ->
        Lwt.return
          (F.div
             [ F.p [F.txt "Click outside or press Escape to close me."]
             ; F.button ~a:[F.a_onclick (fun _ -> Lwt.async close)] [F.txt "OK"]
             ]
          )
      )
  in
  Lwt.return_unit

let demo () =
  let answer, set_answer = React.S.create "" in
  let ask () =
    let* tea =
      Ot.Popup.confirm
        [F.p [F.txt "Would you like some tea?"]]
        [F.txt "Yes"]
        [F.txt "No"]
    in
    set_answer (if tea then "Tea it is." else "No tea, then.");
    Lwt.return_unit
  in
  let button action label =
    F.button ~a:[F.a_onclick (fun _ -> Lwt.async action)] [F.txt label]
  in
  [ button open_popup "Open a popup"
  ; button ask "Ask a question"
  ; F.p [R.txt answer]
  ]
```
`ot_popup.css` places the popup and the background. Give the class `ot-popup` the size and the padding that you want, as the demo does.

```ocaml
val hcf : 
  ?a:[< Html_types.div_attrib ] Eliom.Content.Html.attrib list ->
  ?header:[< Html_types.header_content_fun ] Eliom.Content.Html.elt list ->
  ?footer:[< Html_types.footer_content_fun ] Eliom.Content.Html.elt list ->
  [< Html_types.div_content ] Eliom.Content.Html.elt list ->
  [> `Section ] Eliom.Content.Html.elt
```
Section with header, content and footer. `header` and `footer` are empty by default This is just a short Header and footer can be empty (default) and have fix size. Content has scrollbar if too high.
