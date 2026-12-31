[%%shared.start]

(** {2 Button with a menu}

    The menu opens when the mouse is over the button, or with a tap on a touch
    screen. It uses only CSS: there is no way to open it with the keyboard.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#buttons" title="Live demo of Ot.Buttons" width=375 height=230 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#buttons}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/buttons.css}its
    style sheet}.

    {@ocaml file=buttons.ml[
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
    ]}

    [ot_buttons.css] places the menu, and opens and closes it. The demo adds the
    borders and the colors. *)

open Html_types
open Eliom.Content.Html

val dropdown :
     ?a:div_attrib attrib list
  -> menu:div_content elt list
  -> div_content elt list
  -> div_content elt
(** [dropdown ~menu content] creates a dropdown button with [content] as the
    button's content and [menu] as the menu's content. *)
