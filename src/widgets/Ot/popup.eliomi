(* Ocsigen
 * http://www.ocsigen.org
 *
 * Copyright (C) 2015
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

(** {2 Popup widget}

    A window over the page, with an optional button to close it. The page behind
    does not scroll in the meantime. A popup can also ask a question: the answer
    is a promise, so the code that needs it is written in sequence.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#popup" title="Live demo of Ot.Popup" width=375 height=280 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#popup}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/popup.css}its
    style sheet}.

    {@ocaml file=popup.ml[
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
    ]}

    [ot_popup.css] places the popup and the background. Give the class
    [ot-popup] the size and the padding that you want, as the demo does. *)

open Eliom.Content.Html
open Html_types

val hcf :
     ?a:[< div_attrib] attrib list
  -> ?header:[< header_content_fun] elt list
  -> ?footer:[< footer_content_fun] elt list
  -> [< div_content] elt list
  -> [> `Section] elt
(** Section with header, content and footer.
    [header] and [footer] are empty by default
    This is just a short
    Header and footer can be empty (default) and
    have fix size. Content has scrollbar if too high. *)

[%%client.start]

val popup :
     ?a:[< div_attrib] attrib list
  -> ?enable_scrolling_hack:bool
  -> ?close_button:button_content elt list
  -> ?confirmation_onclose:(unit -> bool Lwt.t)
  -> ?onclose:(unit -> unit Lwt.t)
  -> ?close_on_background_click:bool
  -> ?close_on_escape:bool
  -> ((unit -> unit Lwt.t) -> [< div_content] elt Lwt.t)
  -> [> `Div] elt Lwt.t
(** [ popup ?a ?enable_scrolling_hack
       ?close_button ?confirmation_onclose ?onclose gen_content ]
    Display a modal popup.
    Returns the popup container, in case you need it.

    [enable_scrolling_hack] (default: [true]) toggle the hack setting
    popup background (body) to [fixed] when popups open

    Use [close_button] if you want to add a button to close the popup.

    [confirmation_on_close] is used to ask confirmation to the user
    when closing the popup with the close button. Only relevant if
    one of [close_button], [close_on_background_click], [close_on_escape]
    is supplied.

    [onclose] is a hook called just after the popup has been actually closed.

    [gen_content] is a function taking the function closing the popup as
    parameter, and returning the popup content.

    If [close_on_background_click] (default: false) is true then clicking on the
    background of the popup closes it.

    If [close_on_escape] (default: true if [close_button] is supplied) then
    hitting the escape key will close the popup, unless another popup is open
    above it, or the default action of the event is prevented.
*)

val ask_question :
     ?a:[< div_attrib] attrib list
  -> ?a_hcf:[< div_attrib] attrib list
  -> header:[< header_content] elt list
  -> buttons:
       ([< button_content_fun] elt list * (unit -> 'a Lwt.t) * string list) list
  -> [< div_content] elt list
  -> 'a Lwt.t
(** [ask_question ?a ?a_hcf question buttons]
    Prompt a user, wait for its response and return the selected value.
    [question] is the content of the popup header
    [buttons] is the list of available answers. Each button is a triple
    of [(content, action, classes)]. [action ()] is called to return the
    value when the corresponding button is clicked. *)

val confirm :
     ?a:[< div_attrib] attrib list
  -> [< header_content_fun] elt list
  -> ([< button_content_fun] as 'a) elt list
  -> 'a elt list
  -> bool Lwt.t
(** Shortcut using [ask_question] for prompting the user with a question
    and returning a boolean.
    [confirm ?a question yes no]
    [a] is a traditional optional attributes to add to the popup
    [question] is the content of the popup header
    [yes] is the content of the 'yes' button (returning true)
    [no] is the content of the 'no' button (returning false) *)

val prompt :
     ?a:[< div_attrib] attrib list
  -> ?a_inp:[< input_attrib] attrib list
  -> ?value:string
  -> [< header_content_fun] elt list
  -> ([< button_content_fun] as 'a) elt list
  -> 'a elt list
  -> string option Lwt.t
(** Ask the user for a line of text, like [window.prompt].
    [prompt ?a ?a_inp ?value question ok cancel] returns [Some text] when the
    user clicks on the [ok] button or hits the enter key, and [None] with the
    [cancel] button or the escape key.
    [a] is a list of attributes to add to the popup
    [a_inp] is a list of attributes to add to the input. The browser checks its
    constraints before validating, for example [a_pattern "[a-z]+"]. An empty
    text is accepted unless you add [a_required ()].
    [value] is the initial text (default: empty)
    [question] is the content of the popup header. It must not contain buttons
    or forms, because it is displayed in a form.

    If you call [prompt] when the enter key is pressed (event [keydown]), call
    [preventDefault] on this event. Otherwise the same key press also validates
    the prompt. *)

val enable_page_scroll : unit -> unit
(** Allows to fix the body manually (see [?enable_scrolling_hack] above) *)

val disable_page_scroll : unit -> unit
(** Disable body scrolling hack *)
