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

(** {2 Binary toggle widget}

    A switch between two positions. {!make} returns the element and its state, a
    React signal: the rest of the page can follow it. With the keyboard, Tab goes
    to the current position, and the arrows change it.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#toggle" title="Live demo of Ot.Toggle" width=375 height=110 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#toggle}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/toggle.css}its
    style sheet}.

    {@ocaml file=toggle.ml[
    open Eliom.Content.Html

    let demo () =
      let toggle, on =
        Ot.Toggle.make ~up_txt:"On" ~down_txt:"Off" ~label:"Light" ()
      in
      let state = React.S.map (fun on -> if on then "on" else "off") on in
      [toggle; F.p [F.txt "The light is "; R.txt state; F.txt "."]]
    ]}

    The style of the toggle is in [ot_datetime.css], with the time picker. The
    text of the inactive position is white, for a dark background. On a light
    one, choose another color, as the demo does. *)

val make :
     ?init_up:bool
  -> ?up_txt:string
  -> ?down_txt:string
  -> ?label:string
  -> ?update:bool React.E.t Eliom.Client_value.t
  -> unit
  -> [> `Div] Eliom.Content.Html.elt * bool Eliom.Shared.React.S.t
(** [make ?init_up ?up_txt ?down_txt ?label ()] produces a binary toggle. If
    [init_up] is true, the toggle is originally up (default: down). The
    buttons for the "up" and "down" positions are marked with [up_txt]
    and [down_txt]. [label] is the name of the toggle for screen readers: what
    the user chooses between these two positions. The event [update] changes the
    position from the program. The first part of the output is the toggle, and
    the second part is a Boolean reactive signal, where true means "up". *)
