(* Ocsigen Toolkit
 * http://www.ocsigen.org/ocsigen-toolkit
 *
 * Copyright (C) 2017
 *      Julien Sagot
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

(** {2 Tip widget}

    A small box next to an element, above or below it, where there is enough
    space. It closes with a click anywhere, or when the page scrolls.
    This module exists only in the browser.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#tip" title="Live demo of Ot.Tip" width=375 height=150 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#tip}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/tip.css}its
    style sheet}.

    {@ocaml file=tip.ml[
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
    ]}

    [ot_tip.css] is required. It has no colors: the demo adds them, and the
    arrow. Keep the class [ot-tip-menu]: it places the box. *)

[%%client.start]

open Js_of_ocaml

(** This module implements a [display] function which displays a tip
    (i.e. a box over the page content).

    It appends an element (which is called here "the filter") to body. The
    filter is meant to take the whole page space, in order to capture clicks
    to close the tip.
    The filter contains another element, called the container, which holds
    the content to be displayed.

    [container_a]: container attributes. The default is
    [[a_class ["ot-tip-container"]]], and it is replaced if you provide this
    argument.

    [filter_a]: filter attributes. The default is
    [[a_class ["ot-tip-filter"]]], and it is replaced if you provide this
    argument.

    [position]: specify how the tip should be positioned vertically with respect
    to the [origin] element. By default ([`Ratio 0.5]), the tip is above the
    [origin] element when there is more space above than below the [origin]
    element and vice versa.
    When position is [`Forced_top] or [`Forced_bottom], the tip is always
    above (resp. below) the [origin] element.
    When position is [`Top] or [`Bottom], the tip is above (resp. below)
    the [origin] element unless it does not fit there, in which case
    it is below (resp. above) the [origin] element.
    When position is [`Ratio r], the tip is below the [origin] element if
    the [origin] element is in the top [r] part of the screen, otherwise it
    is above the [origin] element.
    With [`Top], [`Bottom] and [`Ratio r], a tip that fits only on one side
    of the [origin] element is put on that side, and a tip that fits on
    neither side is put at the top of the screen.

    [side]: specify how the tip should be positioned horizontally with
    respect to the [origin] element. By default, the tip is centered; if it
    would not fit on screen, its right hand side or left hand side is aligned
    with the middle of the [origin] element. When side is [`Left] or
    [`Right], the tip and the [origin] element are aligned on the
    right (resp. the left).

    [origin] is the element from which the tip is supposed to pop out.

    [onopen filter container] is called after the filter is appended to body.

    [onclose filter container] is called after the tip has been closed.

    [content] is the function generating the main content. It takes the function
    to close the tip as parameter.

    The tip is also closed when the user clicks anywhere, including inside
    the tip, or scrolls the document.

    [display] returns the filter and the function that closes the tip.
 *)

val display :
     ?container_a:
       [< Html_types.div_attrib > `Class] Eliom.Content.Html.attrib list
  -> ?filter_a:
       [< Html_types.div_attrib > `Class `OnClick] Eliom.Content.Html.attrib
       list
  -> ?position:[`Forced_top | `Top | `Ratio of float | `Bottom | `Forced_bottom]
  -> ?side:[`Left | `Right | `Center]
  -> origin:Dom_html.element Js.t
  -> ?onopen:
       (   [> Html_types.div] Eliom.Content.Html.elt
        -> [> Html_types.div] Eliom.Content.Html.elt
        -> unit
       )
  -> ?onclose:
       (   [> Html_types.div] Eliom.Content.Html.elt
        -> [> Html_types.div] Eliom.Content.Html.elt
        -> unit
       )
  -> content:
       (   (unit -> unit)
        -> [< Html_types.div_content_fun > `Div] Eliom.Content.Html.elt list
       )
  -> unit
  -> [> Html_types.div] Eliom.Content.Html.elt * (unit -> unit)
