(* Ocsigen
 * http://www.ocsigen.org
 *
 * Copyright (C) 2015 Vincent Balat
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

open%client Js_of_ocaml
open%shared Eliom.Content.Html

[%%shared.start]

(** {2 Reactive form widgets}

    Inputs that come with a React signal of their value, and tools to check and
    to send what the user types. They need the style sheet [ot_form.css], loaded
    before yours. Here are two examples. *)

(** {3 Example: a form that checks its fields}

    The button is active only when the three fields are correct: it follows a
    signal computed from their values. There is no [<form>] element: the button
    calls a function of the program.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#form-signup" title="Live demo of Ot.Form with a sign-up form" width=375 height=250 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#form-signup}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/form_signup.css}its
    style sheet}.

    {@ocaml file=form_signup.ml[
    open Js_of_ocaml
    open Eliom.Content.Html

    (* In characters, not in bytes *)
    let length text = (Js.string text)##.length

    let demo () =
      let name, (name_value, _) =
        Ot.Form.reactive_input
          ~a:[F.a_placeholder "Name"; F.a_aria "label" ["Name"]]
          ()
      in
      let password, input, _ =
        Ot.Form.password_input
          ~a:[F.a_aria "label" ["Password"]]
          ~placeholder:"Password, 8 characters or more" ()
      in
      let password_value, _ = Ot.Form.reactify_input input in
      let terms = Ot.Form.reactive_checkbox [F.txt "I accept the terms"] in
      let incomplete =
        React.S.l3
          (fun name password terms ->
            String.trim name = "" || length password < 8 || not terms
          )
          name_value password_value terms#value
      in
      let message, set_message = React.S.create "" in
      let sign_up _ = set_message ("Welcome, " ^ React.S.value name_value ^ "!") in
      [ F.div
          ~a:[F.a_class ["demo-form"]]
          [ name
          ; password
          ; terms#label
          ; Ot.Form.disableable_button
              ~a:[F.a_onclick sign_up]
              ~disabled:incomplete
              [F.txt "Sign up"]
          ; F.p [R.txt message]
          ]
      ]
    ]}
*)

(** {3 Example: inputs}

    Some of the inputs of the module, with their current value on the right. The
    signal of the last one waits until the user stops typing: use it for example
    to search on a server. The value of the first one is an error if the number is
    not between [~min] and [~max].

    {%html:<!--wodoc:iframe src="../../../demo/index.html#form-inputs" title="Live demo of the inputs of Ot.Form" width=375 height=242 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#form-inputs}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/form_inputs.css}its
    style sheet}.

    {@ocaml file=form_inputs.ml[
    open Eliom.Content.Html

    let row name input value =
      F.div
        ~a:[F.a_class ["demo-row"]]
        [F.span [F.txt name]; input; F.span [R.txt value]]

    (* The name of an input, for screen readers *)
    let label name = F.a_aria "label" [name]

    let demo () =
      let size, size_value = Ot.Form.int_input ~min:1 ~max:10 3 in
      let size = F.div ~a:[F.a_role ["group"]; label "Size"] [size] in
      let color, (color_value, _) =
        Ot.Form.reactive_select
          ~a:[label "Color"]
          ~options:["red", "Red"; "green", "Green"; "blue", "Blue"]
          ()
      in
      let gift = Ot.Form.reactive_checkbox ~style:`Toggle [F.txt "Gift"] in
      let date, (date_value, _) =
        Ot.Form.reactive_date_input ~a:[label "Date"] ()
      in
      let search, (_, search_value, _) =
        Ot.Form.debounced_input ~a:[label "Search"] ~delay:0.5 ()
      in
      let string_of_size = function Ok n -> string_of_int n | Error () -> "?" in
      let string_of_date = function
        | Some date -> Ot.Form.string_of_date date
        | None -> "no date"
      in
      [ row "Size" size (React.S.map string_of_size size_value)
      ; row "Color" color color_value
      ; row "Option" gift#label (React.S.map string_of_bool gift#value)
      ; row "Date" date (React.S.map string_of_date date_value)
      ; row "Search" search search_value
      ]
    ]}
*)

(** {3 Reactive components} *)

type%shared 'a react_component =
  'a Eliom.Shared.React.S.t
  * (?step:React.step -> 'a -> unit) Eliom.Shared.Value.t
(** A reactive component: a signal and its setter. *)

(** {3 Client-side utilities} *)

val%client resize_textarea : Dom_html.textAreaElement Js.t -> unit
(** Auto-resize a textarea element to fit its content. *)

val%client set_validity : Dom_html.element Js.t -> bool -> unit
(** [set_validity e b] adds or removes the ["ot-invalid"] class on [e]. *)

val%client valid : Dom_html.element Js.t -> bool
(** [valid e] checks HTML5 validity and absence of the ["ot-invalid"] class. *)

val%client set_custom_validity :
  Dom_html.element Js.t -> (string, string) result -> unit
(** [set_custom_validity e r] sets the HTML5 custom validity message on [e]. *)

val%client select_input_value : Dom_html.event Js.t -> unit
(** [select_input_value ev] selects the text content of the input
    that triggered [ev]. *)

val%client on_enter :
  f:(string -> unit Lwt.t) -> Dom_html.inputElement Js.t -> unit
(** [on_enter ~f inp] calls [f] with the input value when the user
    presses Enter, provided the input is valid. *)

(** {3 Buttons} *)

val%shared disableable_button :
     ?a:[< Html_types.button_attrib] attrib list
  -> ?button_type:[< Eliom.Form_sigs.button_type]
  -> disabled:bool Eliom.Shared.React.S.t
  -> [< Html_types.button_content] elt list
  -> [> `Button] elt
(** A button that can be reactively disabled. *)

(** {3 Toggle button} *)

val%shared reactive_toggle_button :
     ?a:[< Html_types.button_attrib] attrib list
  -> ?init:bool
  -> ?ctrl:bool react_component
  -> [< Html_types.button_content] elt list
  -> [> `Button] elt * bool react_component
(** A toggle button that alternates between on/off states.
    The CSS classes ["ot-toggle-on"] and ["ot-toggle-off"] are set
    reactively on the button element. *)

(** {3 Radio buttons} *)

val%shared radio :
     ?a:[< Html_types.label_attrib] attrib list
  -> ?disabled_s:bool Eliom.Shared.React.S.t
  -> ?checked_s:bool Eliom.Shared.React.S.t
  -> ?name:string
  -> ?before:[< Html_types.label_content_fun > `Input `Span] elt list
  -> [< Html_types.span_content] elt list
  -> [> `Label] elt * [> `Input] elt
(** A single radio button with label. *)

val%shared radio_buttons :
     ?a:[< Html_types.label_attrib] attrib list
  -> ?disabled_s:int list Eliom.Shared.React.S.t
  -> selection_react:int option react_component
  -> name:string
  -> [< Html_types.span_content] elt list list
  -> Html_types.div_content elt list
(** A group of radio buttons with reactive selection. *)

val%shared radio_selector :
     ?a:[< Html_types.div_attrib > `Class] attrib list
  -> selection_react:int option react_component
  -> name:string
  -> label:[< Html_types.div_content] elt list
  -> [< Html_types.span_content] elt list list
  -> [> `Div] elt
(** A styled container with label for a group of radio buttons. *)

(** {3 Reactive inputs} *)

val%shared reactify_input :
     ?input_r:string react_component
  -> ?value:string
  -> ?validate:(string -> bool) Eliom.Client_value.t
  -> [`Input | `Textarea] elt
  -> string Eliom.Shared.React.S.t * (string -> unit) Eliom.Client_value.t
(** Make an existing input or textarea element reactive.
    Returns a signal tracking the current value and a setter. *)

val%shared reactive_input :
     ?a:[< Html_types.input_attrib] attrib list
  -> ?input_r:string react_component
  -> ?value:string
  -> ?validate:(string -> bool) Eliom.Client_value.t
  -> unit
  -> [> `Input] elt
     * (string Eliom.Shared.React.S.t * (string -> unit) Eliom.Client_value.t)
(** Create a reactive text input. Returns the element and
    a (signal, setter) pair. *)

val%shared textarea :
     ?a:[< Html_types.textarea_attrib] attrib list
  -> ?a_rows:int
  -> ?resize:bool
  -> ?a_placeholder:string
  -> string
  -> [> `Textarea] elt
(** Create a textarea, optionally with auto-resize. *)

val%shared reactive_textarea :
     ?a:[< Html_types.textarea_attrib] attrib list
  -> ?a_rows:int
  -> ?resize:bool
  -> ?a_placeholder:string
  -> ?value:string
  -> ?validate:(string -> bool) Eliom.Client_value.t
  -> unit
  -> [> `Textarea] elt
     * (string Eliom.Shared.React.S.t * (string -> unit) Eliom.Client_value.t)
(** Create a reactive textarea. *)

(** {3 Debounced input} *)

val%shared debounced_input :
     ?a:[< Html_types.input_attrib] attrib list
  -> ?delay:float
  -> ?value:string
  -> ?validate:(string -> bool) Eliom.Client_value.t
  -> unit
  -> [> `Input] elt
     * ( string Eliom.Shared.React.S.t
       * string Eliom.Shared.React.S.t
       * (string -> unit) Eliom.Client_value.t
       )
(** A reactive input where the debounced signal updates only after
    [delay] seconds (default 0.3) of inactivity. Returns
    [(input, (raw_signal, debounced_signal, setter))].
    [raw_signal] updates on every keystroke; [debounced_signal]
    waits for the user to stop typing. [setter] changes the text and both
    signals, without delay. *)

(** {3 Enter key binding} *)

val%shared lwt_bind_input_enter :
     ?validate:(string -> bool) Eliom.Client_value.t
  -> ?button:[`Button] elt
  -> [`Input] elt
  -> (string -> unit Lwt.t) Eliom.Client_value.t
  -> unit
(** Bind an Lwt action to an existing input, triggered on Enter key
    or optional button click. *)

val%shared lwt_bound_input_enter :
     ?a:[< Html_types.input_attrib] attrib list
  -> ?button:[`Button] elt
  -> ?validate:(string -> bool) Eliom.Client_value.t
  -> (string -> unit Lwt.t) Eliom.Client_value.t
  -> [> `Input] elt
(** Create an input with an Lwt action triggered on Enter key. *)

(** {3 Checkboxes} *)

type%shared checkbox_position = [`Left | `Right | `None]
type%shared checkbox_style = [`Box | `Bullet | `Small_bullet | `Toggle]

val%shared checkbox :
     ?a:[< Html_types.label_attrib] attrib list
  -> ?a_inp:[< Html_types.input_attrib] attrib list
  -> ?required:bool
  -> ?position:checkbox_position
  -> ?checked:bool
  -> ?readonly:bool
  -> ?disabled:bool
  -> ?style:checkbox_style
  -> ?mobile_style:checkbox_style
  -> [< Html_types.span_content] elt list
  -> [> `Label] elt * [> `Input] elt
(** A customizable checkbox with position and style options. *)

val%shared reactive_checkbox :
     ?a:[< Html_types.label_attrib] attrib list
  -> ?a_inp:[< Html_types.input_attrib] attrib list
  -> ?position:checkbox_position
  -> ?checked:bool
  -> ?readonly:bool
  -> ?disabled:bool
  -> ?style:checkbox_style
  -> ?mobile_style:checkbox_style
  -> ?ctrl:
       bool Eliom.Shared.React.S.t
       * (?step:React.step -> bool -> unit) Eliom.Shared.Value.t
  -> [< Html_types.span_content] elt list
  -> < label : [> `Label] elt
     ; input : [> `Input] elt
     ; value : bool Eliom.Shared.React.S.t
     ; manually_changed : bool Eliom.Shared.React.S.t >
(** A reactive checkbox. The returned object provides:
    - [label]: the label element
    - [input]: the input element
    - [value]: a signal tracking whether it is checked
    - [manually_changed]: a signal tracking whether the user changed it *)

(** {3 Validation} *)

val%shared input_validation_tools :
     ?init:string
  -> ?set_focus:(bool -> unit) Eliom.Client_value.t
  -> ?result_iter:
       (Js_of_ocaml.Dom_html.inputElement Js_of_ocaml.Js.t -> string -> unit)
       Eliom.Client_value.t
  -> ?invalid_class:string
  -> (string -> (string, string) Result.t) Eliom.Shared.Value.t
  -> [> Html_types.input_attrib] attrib list
     * [> `Class] attrib
     * (string, string) Result.t Eliom.Shared.React.S.t
(** Given a validation function, builds the necessary [oninput] and [onblur]
    attributes for an input, a reactive class attribute for error states,
    and a signal with the validation result.

    The invalid class is only shown after the first blur (graceful). *)

val%shared graceful_invalid_style : [`Input] elt -> unit
(** Adds the ["ot-invalid"] class after each blur. This allows styling
    for invalidity without showing errors before the user interacts.
    Inspired by [:-moz-ui-invalid]. *)

(** {3 Integer inputs} *)

val%shared optional_int_input :
     ?min:int
  -> ?max:int
  -> ?size:int
  -> int option
  -> [> `Div] elt * (int option, unit) result Eliom.Shared.React.S.t
(** An integer input with +/- buttons that can be empty (None).
    Displays ["-"] when empty. The bounds are the ones of {!int_input}. *)

val%shared int_input :
     ?min:int
  -> ?max:int
  -> ?size:int
  -> int
  -> [> `Div] elt * (int, unit) result Eliom.Shared.React.S.t
(** An integer input with +/- buttons. The value is [Error ()] if the text is not
    an integer between [min] (default: 0) and [max] (default: no limit). On the
    server, [min_int] and [max_int] are too large for the client. *)

(** {3 Password input} *)

val%shared password_input :
     ?a:[< Html_types.input_attrib] attrib list
  -> ?placeholder:string
  -> unit
  -> [> `Div] elt * [> `Input] elt * bool react_component
(** A password input with a visibility toggle button.
    Returns [(container, input, (visible_signal, set_visible))].
    The toggle switches between [type=password] and [type=text].
    CSS classes: [ot-password-container], [ot-password-input],
    [ot-password-toggle], [ot-password-toggle-show], [ot-password-toggle-hide]. *)

(** {3 Password toggle (non-reactive)} *)

val%shared password_toggle : [< Html_types.input] elt -> [> `Div] elt
(** [password_toggle inp] wraps an existing password input element [inp]
    in a container with a visibility toggle button.
    Unlike {!password_input}, this does not use reactive signals: it
    manipulates the DOM directly on click, making it suitable for use
    with [D.Form.input] in Eliom forms.
    CSS classes: [ot-password-container],
    [ot-password-toggle], [ot-password-toggle-show], [ot-password-toggle-hide]. *)

(** {3 Prevent double submit} *)

val%shared prevent_double_submit :
     ?a:[< Html_types.button_attrib] attrib list
  -> ?button_type:[< Eliom.Form_sigs.button_type]
  -> f:(unit -> unit Lwt.t) Eliom.Client_value.t
  -> [< Html_types.button_content] elt list
  -> [> `Button] elt
(** A button that disables itself while the action [f] is running,
    preventing double submissions. *)

(** {3 Reactive select} *)

val%shared reactive_select :
     ?a:[< Html_types.select_attrib] attrib list
  -> options:(string * string) list
  -> ?selected:string
  -> unit
  -> [> `Select] elt * string react_component
(** [reactive_select ~options ()] creates a [<select>] element with
    reactive selection tracking. [options] is a list of [(value, label)]
    pairs. Returns the element and a [(signal, setter)] pair.
    The setter can be used to change the selection programmatically. *)

(** {3 Misc} *)

val%shared validate_as_int : string -> (int option, unit) result
(** Validate a string as an optional integer. Returns [Ok None] for
    empty strings or ["-"], [Ok (Some n)] for valid integers,
    [Error ()] otherwise. *)

val%shared none_input_value : string
(** The string ["-"], used as placeholder for empty optional int inputs. *)

(** {3 Reactive fieldset} *)

val%shared reactive_fieldset :
     ?a:[< Html_types.fieldset_attrib] attrib list
  -> disabled:bool Eliom.Shared.React.S.t
  -> [< Html_types.fieldset_content] elt list
  -> [> `Fieldset] elt
(** A fieldset that can be reactively disabled.
    When disabled, all form elements inside are disabled by the browser. *)

(** {3 Date and time inputs} *)

val%shared parse_date : string -> (int * int * int) option
(** Parse a date string in [YYYY-MM-DD] format. *)

val%shared parse_time : string -> (int * int) option
(** Parse a time string in [HH:MM] format. *)

val%shared string_of_date : int * int * int -> string
(** Format a [(year, month, day)] triple as [YYYY-MM-DD]. *)

val%shared string_of_time : int * int -> string
(** Format a [(hours, minutes)] pair as [HH:MM]. *)

val%shared reactive_date_input :
     ?a:[< Html_types.input_attrib] attrib list
  -> ?value:int * int * int
  -> unit
  -> [> `Input] elt * (int * int * int) option react_component
(** A reactive HTML5 date input. The signal carries
    [Some (year, month, day)] or [None] when empty. *)

val%shared reactive_time_input :
     ?a:[< Html_types.input_attrib] attrib list
  -> ?value:int * int
  -> unit
  -> [> `Input] elt * (int * int) option react_component
(** A reactive HTML5 time input. The signal carries
    [Some (hours, minutes)] or [None] when empty. *)

(** {2 Tab cycling (client-only)} *)

module%client Tabbable : sig
  (** An HTML element which can be selected by pressing the tab key. *)
  class type t = object
    inherit Dom_html.element
    method tabIndex : int Js.prop
  end
end

val%client setup_tabcycle : #Tabbable.t Js.t list -> unit
(** [setup_tabcycle] makes tab key loop over child elements of an element and
    only these elements. *)

val%client setup_tabcycle_auto : Dom_html.element Js.t -> unit
(** [setup_tabcycle_auto] scans an element for tabbable elements (buttons, inputs)
    and feeds them to [setup_tabcycle] *)

val%client setup_form : Dom_html.element Js.t -> unit
(** Scan for focusable elements, apply [setup_tabcycle_auto] to them and
    focus the first. *)

val%client prevent_tab : Dom_html.element Js.t -> unit -> unit
(** [prevent_tab e] prevents [e] (and its children) to be focused with tab key.
    A function to restore the initial status is returned. *)
