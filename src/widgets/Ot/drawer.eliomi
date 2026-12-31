(* Ocsigen
 * http://www.ocsigen.org
 *
 * Copyright (C) 2015-09
 *      Vincent Balat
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

(** {2 Drawer menu for mobile and Web applications}

    A panel, usually a menu, that comes from a side of the screen: the left one
    by default. It has its own button. It closes with a click outside, or when
    the user pushes it back with a finger on a touch screen. The program can
    also open and close it.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#drawer" title="Live demo of Ot.Drawer" width=375 height=280 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#drawer}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/drawer.css}its
    style sheet}.

    {!drawer} returns the element, a function to open it, and a function to
    close it. Here the items of the menu close the drawer, so they are added
    after its creation.

    {@ocaml file=drawer.ml[
    open Eliom.Content.Html

    let demo () =
      let page, go_to = React.S.create "Home" in
      let menu = D.ul ~a:[D.a_class ["demo-drawer-menu"]] [] in
      let drawer, open_drawer, close_drawer = Ot.Drawer.drawer [menu] in
      let item name =
        let choose _ = go_to name; close_drawer () in
        F.li [F.button ~a:[F.a_onclick choose] [F.txt name]]
      in
      Manip.appendChildren menu [item "Home"; item "Messages"; item "Settings"];
      [ drawer
      ; F.div
          ~a:[F.a_class ["demo-drawer-page"]]
          [ F.p [F.txt "Page: "; R.txt page]
          ; F.button
              ~a:[F.a_onclick (fun _ -> open_drawer ())]
              [F.txt "Open the menu"]
          ]
      ]
    ]}

    [ot_drawer.css] is required. The demo adds the style of the menu. *)

val drawer :
     ?a:[< Html_types.div_attrib] Eliom.Content.Html.attrib list
  -> ?position:[`Top | `Right | `Bottom | `Left]
  -> ?opened:bool
  -> ?swipe:bool
  -> ?transition_duration:float
  -> ?onclose:(unit -> unit) Eliom.Client_value.t
  -> ?onopen:(unit -> unit) Eliom.Client_value.t
  -> ?wrap_close:
       (   (unit -> unit) Eliom.Client_value.t
        -> (unit -> unit) Eliom.Client_value.t
       )
  -> ?wrap_open:
       (   (unit -> unit) Eliom.Client_value.t
        -> (unit -> unit) Eliom.Client_value.t
       )
  -> [< Html_types.div_content] Eliom.Content.Html.elt list
  -> [> `Div] Eliom.Content.Html.elt
     * (unit -> unit) Eliom.Client_value.t
     * (unit -> unit) Eliom.Client_value.t
(** Build a drawer menu on the left, right, top or bottom of the screen.
    Returns the DOM element, and functions to open and close the menu.
    It is also possible to open or close the menu by clicking on a button,
    and to swipe the menu to close it.

    If [opened] is true (false by default), the drawer is initialized in its
    opened state.

    If [swipe] is true (default), the user can swipe to close the drawer. A
    short swipe is enough if it is fast.

    [transition_duration] is the maximum duration of the opening and of the
    closing, in seconds (0.3 by default).

    If present, function [onclose] is called just after the drawer is closed (not
    if it is opened again before), and function [onopen] just before it starts
    opening.

    The content of a closed drawer is hidden: it cannot take the focus. To give the
    focus to an element when the drawer opens, use [wrap_open], and do it after
    the call of the function, not in [onopen]. The CSS transitions of this element
    must not include [visibility] (as [transition: all] does).

    [wrap_close] and [wrap_open] can be used to customize calls to [close] and
    [open_] functions when the drawer closing or opening is triggered. For
    example, drawer closing can be disabled using [wrap_close].
*)
