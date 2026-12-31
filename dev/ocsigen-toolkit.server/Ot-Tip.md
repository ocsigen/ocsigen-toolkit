# Module `Ot.Tip`

### Tip widget

A small box next to an element, above or below it, where there is enough space. It closes with a click anywhere, or when the page scrolls. This module exists only in the browser.

[Live demo of Ot.Tip](../../../demo/index.html#tip)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#tip), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/tip.css).

```ocaml
open Js_of_ocaml
open Eliom.Content.Html

let show_tip origin =
  ignore
    (Ot.Tip.display
       ~container_a:[F.a_class ["ot-tip-menu"; "demo-tip"]]
       ~origin
       ~content:(fun _close -> [F.div [F.txt "Click anywhere to close me."]])
       ()
    )

let demo () =
  let help =
    F.button
      ~a:
        [ F.a_aria "label" ["Help"]
        ; F.a_onclick (fun ev -> Js.Opt.iter ev##.currentTarget show_tip)
        ]
      [F.txt "?"]
  in
  [F.p [F.txt "Do you need some help? "; help]]
```
`ot_tip.css` is required. It has no colors: the demo adds them, and the arrow. Keep the class `ot-tip-menu`: it places the box.
