(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2015
 * Vasilis Papavasileiou
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

[%%shared.start]

(** {2 Range selection widget}

    The user chooses a value in a list, with two buttons. After the last value,
    the widget goes back to the first one. With the keyboard, Tab goes to the
    value, Up and Down do the same as the buttons, and Home and End go to the
    first and to the last value.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#range" title="Live demo of Ot.Range" width=375 height=177 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#range}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/range.css}its
    style sheet}.

    {@ocaml file=range.ml[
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
        Ot.Range.make ~txt_up:"▲" ~txt_down:"▼" ~f:(Array.get days) ~label:"Day"
          ~label_up:"Next day" ~label_down:"Previous day" (Array.length days)
      in
      [ range
      ; F.p
          [F.txt "See you on "; R.txt (React.S.map (Array.get days) day); F.txt "."]
      ]
    ]}

    The toolkit has no style sheet for this widget: start from the one of the
    demo. *)

val make :
     ?txt_up:string
  -> ?txt_down:string
  -> ?f:(int -> string)
  -> ?lb:int
  -> ?label:string
  -> ?label_up:string
  -> ?label_down:string
  -> int
  -> [> `Div] Eliom.Content.Html.elt * int Eliom.Shared.React.S.t
(** [make ?txt_up ?txt_down ?f ?lb ub] produces a widget for picking
    one of the values in [\[lb, ub)] via "up" and "down" buttons marked
    with the text [txt_up] and [txt_down]. [f i] provides the text
    displayed for the [i]-th value, for [i] in [\[lb, ub)].

    [label], [label_up] and [label_down] are the names of the value and of the
    two buttons for screen readers. Without them, the value has no name, and the
    buttons have the one that is displayed: give them if it is only a
    symbol. *)
