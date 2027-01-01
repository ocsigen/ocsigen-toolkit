# Module `Ot.Buttons`

### Button with a menu

The menu opens when the mouse is over the button, or with a tap on a touch screen.

With the keyboard, Enter, Space or Down opens the menu when the button has the focus. Tab and the arrows go to its links, buttons and form fields. In a form field, the arrows keep their usual effect. Escape closes the menu, and it also closes when the focus leaves it, or when the user chooses a link or a button. To keep it open after a choice, for example if the menu contains a calendar, stop the propagation of the event `click`.

[Live demo of Ot.Buttons](../../../demo/index.html#buttons)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#buttons), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/buttons.css).

```ocaml
open Eliom.Content.Html

let demo () =
  let choice, choose = React.S.create "nothing yet" in
  let item name =
    F.button ~a:[F.a_onclick (fun _ -> choose name)] [F.txt name]
  in
  [ F.p [F.txt "You chose: "; R.txt choice; F.txt "."]
  ; Ot.Buttons.dropdown
      ~a:[F.a_class ["demo-menu"]]
      ~menu:[item "Open"; item "Rename"; item "Delete"]
      [F.txt "File"]
  ]
```
`ot_buttons.css` places the menu, and opens and closes it. The demo adds the borders and the colors.

```ocaml
val dropdown : 
  ?a:Html_types.div_attrib Eliom.Content.Html.attrib list ->
  menu:Html_types.div_content Eliom.Content.Html.elt list ->
  Html_types.div_content Eliom.Content.Html.elt list ->
  Html_types.div_content Eliom.Content.Html.elt
```
`dropdown ~menu content` creates a dropdown button with `content` as the button's content and `menu` as the menu's content. `content` is already in an element with the role of a button: it should not contain another button or a link.
