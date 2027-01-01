(* Ocsigen-widgets
 * http://www.ocsigen.org/ocsigen-widgets
 *
 * Copyright (C) 2014 Université Paris Diderot
 *      Enguerrand Decorne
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

(** {2 Color picker}

    {!make} returns the color picker and the color that the user chooses, a
    React signal. The color is given by its hue, its saturation and its value, and
    {!hsv_to_rgb} converts it. With the keyboard, Tab goes to the hue, then to the
    square, and the arrows move the mark: ten times faster with Shift. Page Up,
    Page Down, Home and End also move it.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#color-picker" title="Live demo of Ot.Color_picker" width=375 height=275 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#color-picker}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/color_picker.css}its
    style sheet}.

    {@ocaml file=color_picker.ml[
    open Eliom.Content.Html

    let css_color (hue, saturation, value) =
      let red, green, blue = Ot.Color_picker.hsv_to_rgb hue saturation value in
      Printf.sprintf "rgb(%.0f, %.0f, %.0f)" red green blue

    let demo () =
      let picker, color = Ot.Color_picker.make ~hsv:(210, 0.8, 0.8) () in
      let color = React.S.map css_color color in
      [ picker
      ; F.p
          [ F.span
              ~a:
                [ F.a_class ["demo-color"]
                ; R.a_style (React.S.map (( ^ ) "background-color: ") color)
                ]
              []
          ; R.txt color
          ]
      ]
    ]}

    [ot_color_picker.css] is required. The demo adds the style of the rectangle
    that shows the color. *)

val hsv_to_rgb : int -> float -> float -> float * float * float
(** [hsv_to_rgb h s v] converts HS(V/L) colors to RGB. *)

val make :
     ?a:[< Html_types.div_attrib > `Class] Eliom.Content.Html.attrib list
  -> ?hsv:int * float * float
  -> ?update:(int * float * float) React.E.t Eliom.Client_value.t
  -> ?labels:string * string * string
  -> unit
  -> [> `Div] Eliom.Content.Html.D.elt
     * (int * float * float) Eliom.Shared.React.S.t
(** [make ()] produces a color picker. 
    [?a] is an optional parameter to add html attributes to main element, by default 
    it is the empty list 
    [?hsv] hue, saturation and value of the initial color displayed by the color 
    picker
    [?update] is an optional React event that allows to change the selected color
    from outside
    [?labels] are the names of the hue, of the saturation and of the value for
    screen readers (default: [("Hue", "Saturation", "Value")]) *)
