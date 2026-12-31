(* Ocsigen Toolkit
 * http://www.ocsigen.org/ocsigen-toolkit
 *
 * Copyright (C) 2026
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

(** {2 Autocompletion}

    A text input that suggests values while the user is typing.

    {3 Example}

    Choose a suggestion with the mouse, or with the arrow keys and Enter. You can
    also type its whole text, with the same capital letters. Another text is
    refused when you leave the field.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#autocomplete" title="Live demo of Ot.Autocomplete" width=375 height=285 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#autocomplete}Open the demo in its own page}

    {@ocaml file=autocomplete.ml[
    open Eliom.Content.Html
    open Lwt.Syntax

    let cities =
      String.split_on_char ' '
        "Amsterdam Athens Barcelona Berlin Bordeaux Bristol Brussels Budapest \
         Cambridge Copenhagen Dublin Florence Geneva Hamburg Helsinki Lisbon \
         London Lyon Madrid Marseille Milan Munich Naples Oslo Paris Porto Prague \
         Rome Stockholm Toulouse Vienna Warsaw"

    (* In a real application, this is often a request to a server *)
    let search text =
      let+ () = Js_of_ocaml_lwt.Lwt_js.sleep 0.3 in
      let prefix = String.lowercase_ascii text in
      List.filter
        (fun city -> String.starts_with ~prefix (String.lowercase_ascii city))
        cities

    let demo () =
      let field, _, (city, _) =
        Ot.Autocomplete.make
          ~a_inp:[F.a_placeholder "City"; F.a_aria "label" ["City"]]
          ~to_string:Fun.id search
      in
      let message = function
        | None -> "Where do you live? Try the letter B."
        | Some city -> "You live in " ^ city ^ "."
      in
      [field; F.p [R.txt (React.S.map message city)]]
    ]}

    {3 In a client-server application}

    The widget can also be created in shared code. The suggestions are computed
    by [search_cities], a function that can be called from the client (for example
    an RPC) and returns the cities whose name contains a given text:

    {[
      let%shared city_input () =
        let field, input, (city, set_city) =
          Ot.Autocomplete.make
            ~a_inp:[Eliom.Content.Html.F.a_placeholder "City"]
            ~to_string:[%shared fun city -> city.name]
            [%client search_cities]
        in
        ...
    ]}

    [city] is a signal of type [city option], and [set_city] changes its value.

    {3 Several values}

    {!make_multiple} displays the chosen values before the input. Each one has a
    button to remove it, and Backspace in the empty input removes the last one.
    With [max], the input is read-only once there are enough values. This demo
    uses the search function of the first one.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#autocomplete-multiple" title="Live demo of Ot.Autocomplete, several values" width=375 height=320 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#autocomplete-multiple}Open the demo in its own page}

    {@ocaml file=autocomplete_multiple.ml[
    open Eliom.Content.Html

    let max = 4

    let demo () =
      let field, _, (cities, _) =
        Ot.Autocomplete.make_multiple
          ~a_inp:[F.a_placeholder "Add a city"; F.a_aria "label" ["Add a city"]]
          ~max ~value:["Paris"; "Rome"] ~to_string:Fun.id Autocomplete.search
      in
      let message cities =
        Printf.sprintf "%d of %d cities chosen." (List.length cities) max
      in
      [field; F.p [R.txt (React.S.map message cities)]]
    ]}

    {3 Value}

    The value changes when the user chooses a suggestion, with the mouse or with
    the arrow keys and Enter (or Tab). It does not change while the user is
    typing. When the user leaves the field, or presses Enter without having
    highlighted a suggestion:

    - an empty text removes the value,
    - the text of exactly one of the suggestions chooses it (with the same case
      and the same accents),
    - for another text, the value is the result of [of_string].

    If [of_string] returns [None], which is the default, the text is refused:
    when the user leaves the field, the text of the current value comes back.
    Use [of_string] to accept values that are not in the suggestions, for example
    an e-mail address.

    If a search is running, or waiting for the end of [delay], when the user
    leaves the field, it is done at once, and its result is used. So the value may
    change a short time after the user has left the field, for example by clicking
    on a button that uses this value. Enter only uses the suggestions displayed at
    this moment.

    A text typed before the client program starts, or restored by the browser when
    the page is reloaded, is used in the same way: the value may change just after
    the page is loaded.

    While the text differs from the text of the value, Enter does not submit the
    form.

    {3 Suggestions}

    The search function is called when the text has at least [min_length]
    characters (1 by default), [delay] seconds after the last change (0.3 by
    default). The previous suggestions stay displayed during the search. If the
    text changes before the result, this result is ignored. If the search fails,
    the error is written in the console.

    The arrow keys search at once if the list is closed. Escape closes the list,
    or stops the search: the suggestions are not used any more for the text.

    With [~min_length:0], suggestions are also displayed when the user enters the
    empty field.

    {3 Style}

    Use the CSS file [ot_autocomplete.css]: the demos need nothing else. The
    returned element has class [ot-autocomplete], and also:

    - [ot-autocomplete-open] when suggestions are displayed,
    - [ot-autocomplete-loading] while the search function is running, but not
      during [delay],
    - [ot-autocomplete-error] when a search failed, until the text changes, the
      arrow keys start a new search, or the user leaves the field.

    It contains the input, with class [ot-autocomplete-input], and the list of
    suggestions, with class [ot-autocomplete-list]. Each suggestion has class
    [ot-autocomplete-item], and [ot-autocomplete-highlighted] for the one chosen
    with the arrow keys. *)

val make :
     ?a:[< Html_types.div_attrib] Eliom.Content.Html.attrib list
  -> ?a_inp:[< Html_types.input_attrib] Eliom.Content.Html.attrib list
  -> ?delay:float
  -> ?min_length:int
  -> ?list_label:string
  -> ?equal:('a -> 'a -> bool) Eliom.Shared.Value.t
  -> ?of_string:(string -> 'a option) Eliom.Client_value.t
  -> ?render:
       ('a -> Html_types.div_content Eliom.Content.Html.elt list)
       Eliom.Client_value.t
  -> ?value:'a
  -> to_string:('a -> string) Eliom.Shared.Value.t
  -> (string -> 'a list Lwt.t) Eliom.Client_value.t
  -> [> `Div] Eliom.Content.Html.elt
     * [> `Input] Eliom.Content.Html.elt
     * 'a option Form.react_component
(** [make ~to_string search] returns the widget, the input it contains, and the
    reactive value with its setter. [search text] returns the suggestions for
    [text].

    [to_string] is the text of a value in the input. The suggestions are
    displayed with [render], by default this same text. They must not contain
    links or buttons: a click anywhere in a suggestion chooses it.

    The setter replaces the text in the input, even while the user is typing.

    [value] is the initial value. [equal] is the equality of values, by default
    the structural one. Give another one if the values contain functions, or if
    only an identifier is to be compared.

    [a] and [a_inp] are attributes of the returned element and of the input.
    [list_label] is the name of the list for screen readers ("Suggestions" by
    default). *)

val make_multiple :
     ?a:[< Html_types.div_attrib] Eliom.Content.Html.attrib list
  -> ?a_inp:[< Html_types.input_attrib] Eliom.Content.Html.attrib list
  -> ?delay:float
  -> ?min_length:int
  -> ?list_label:string
  -> ?max:int
  -> ?remove_label:string
  -> ?equal:('a -> 'a -> bool) Eliom.Shared.Value.t
  -> ?of_string:(string -> 'a option) Eliom.Client_value.t
  -> ?render:
       ('a -> Html_types.div_content Eliom.Content.Html.elt list)
       Eliom.Client_value.t
  -> ?value:'a list
  -> to_string:('a -> string) Eliom.Shared.Value.t
  -> (string -> 'a list Lwt.t) Eliom.Client_value.t
  -> [> `Div] Eliom.Content.Html.elt
     * [> `Input] Eliom.Content.Html.elt
     * 'a list Form.react_component
(** [make_multiple ~to_string search] is like {!make}, for several values. The
    values chosen by the user are displayed before the input, with [to_string],
    in the order of their choice. A value is not suggested any more once it is
    chosen.

    A button after each value removes it. [remove_label] is the name of this
    button for screen readers, followed by the text of the value ("Remove" by
    default). The Backspace key, in the empty input, removes the last value.

    Once there are [max] values, the input is read-only until one of them is
    removed. Without [max], there is no limit. The setter does not check it.

    The setter does not change the text that the user is typing, unless there are
    [max] values. If [a_inp] makes the input read-only, the values can still be
    removed.

    When the user leaves the field, or presses Enter, the text is added to the
    values if it is the one of exactly one suggestion, or if [of_string] accepts
    it. Otherwise it is erased when the user leaves the field.

    The returned element also has class [ot-autocomplete-multiple], and
    [ot-autocomplete-full] when there are [max] values. The values are in a list
    with class [ot-autocomplete-values]. Each one has class
    [ot-autocomplete-value], and its button class [ot-autocomplete-remove]. *)
