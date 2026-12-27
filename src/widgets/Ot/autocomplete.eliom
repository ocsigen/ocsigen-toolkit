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

open%client Js_of_ocaml
open%client Js_of_ocaml_lwt
open%client Lwt.Syntax
open%shared Eliom.Content.Html

type%client search_state =
  | Idle
  | Delayed (* It starts at the end of the delay. *)
  | Running

(* The client side of a widget. The functions come from the arguments of the
   widget, except [suggested], and [choose] and [clear], that change its value. *)
type%client 'a t =
  { container : Dom_html.element Js.t
  ; input : Dom_html.inputElement Js.t
  ; list : Html_types.ul elt
  ; delay : float
  ; min_length : int
  ; to_string : 'a -> string
  ; of_string : string -> 'a option
  ; render : 'a -> Html_types.div_content elt list
  ; search : string -> 'a list Lwt.t
  ; suggested : 'a -> bool (* Whether a result of [search] is displayed *)
  ; choose : 'a -> unit
  ; clear : unit -> unit
  ; mutable value_text : string
        (* The text of the input when the user has not modified it *)
  ; mutable items : ('a * Html_types.li elt) array
        (* The suggestions displayed *)
  ; mutable highlighted : int option (* Position in [items] *)
  ; mutable request : int
        (* Number of the current search. The other results are ignored. *)
  ; mutable search_state : search_state
  }

let%client text w = Js.to_string w.input##.value
let%client edited w = text w <> w.value_text

(* The text is read again because the browser may change it (no newline). *)
let%client set_text w s =
  w.input##.value := Js.string s;
  w.value_text <- text w

let%client set_class elt class_ b =
  let class_ = Js.string class_ in
  if b then elt##.classList##add class_ else elt##.classList##remove class_

let%client set_attribute elt name value =
  elt##setAttribute (Js.string name) (Js.string value)

let%client has_focus w =
  Js.Opt.case
    Dom_html.document##.activeElement
    (fun () -> false)
    (fun elt -> Js.strict_equals elt (w.input :> Dom_html.element Js.t))

(* -- List of suggestions ----------------------------------------- *)

let%client is_open w = Array.length w.items > 0

let%client highlight w position =
  let update position b =
    match position with
    | None -> ()
    | Some i ->
        let item = To_dom.of_li (snd w.items.(i)) in
        set_class item "ot-autocomplete-highlighted" b;
        set_attribute item "aria-selected" (string_of_bool b);
        set_attribute w.input "aria-activedescendant"
          (if b then Js.to_string item##.id else "");
        if b then Dom_html.scrollIntoView ~block:(Js.string "nearest") item
  in
  update w.highlighted false;
  w.highlighted <- position;
  update position true

let%client show w items =
  highlight w None;
  w.items <- Array.of_list items;
  (* The suggestions of a closed list are only hidden: a suggestion removed
     during a click would look like a click outside the widget. *)
  if is_open w then Manip.replaceChildren w.list (List.map snd items);
  set_class w.container "ot-autocomplete-open" (is_open w);
  set_attribute w.input "aria-expanded" (string_of_bool (is_open w))

let%client stop_search w =
  w.request <- w.request + 1;
  w.search_state <- Idle;
  set_class w.container "ot-autocomplete-loading" false;
  set_class w.container "ot-autocomplete-error" false

let%client close w = stop_search w; show w []

(* Closes the list and displays the text of the value. *)
let%client reset w = close w; set_text w w.value_text

(* The text is not the one of the user any more when the value changes: the
   application may move the focus at this moment. *)
let%client select w x = reset w; w.choose x

(* Uses the text typed by the user as a value. Does nothing if it is refused. *)
let%client validate w =
  let text = text w in
  if text = ""
  then (close w; set_text w ""; w.clear ())
  else
    let same_text (x, _) = w.to_string x = text in
    match List.filter same_text (Array.to_list w.items) with
    | [(x, _)] -> select w x
    | _ -> Option.iter (select w) (w.of_string text)

(* The user has left the field. [validate] calls functions of the application,
   which may raise an exception. *)
let%client leave w =
  Fun.protect
    ~finally:(fun () -> reset w)
    (fun () -> if edited w then validate w)

let%client suggestion w i x =
  let list_id = Js.to_string (To_dom.of_ul w.list)##.id in
  ( x
  , D.li
      ~a:
        [ D.a_class ["ot-autocomplete-item"]
        ; D.a_id (Printf.sprintf "%s-%d" list_id i)
        ; D.a_role ["option"]
        ; D.a_aria "selected" ["false"]
        ; D.a_onclick (fun ev -> Dom.preventDefault ev; select w x)
        ]
      (w.render x) )

let%client search ?(delay = 0.) w =
  stop_search w;
  let request = w.request in
  if Js.to_bool w.input##.readOnly || w.input##.value##.length < w.min_length
  then show w []
  else (
    w.search_state <- Delayed;
    Lwt.async (fun () ->
        let* () = Lwt_js.sleep delay in
        if request <> w.request
        then Lwt.return_unit
        else (
          w.search_state <- Running;
          set_class w.container "ot-autocomplete-loading" true;
          let* result =
            Lwt.catch
              (fun () ->
                let* values = w.search (text w) in
                Lwt.return_ok
                  (List.mapi (suggestion w) (List.filter w.suggested values))
              )
              Lwt.return_error
          in
          if request = w.request
          then (
            stop_search w;
            ( match result with
            | Ok items -> show w items
            | Error exn ->
                Console.console##error
                  (Js.string ("Ot.Autocomplete: " ^ Printexc.to_string exn));
                show w [];
                set_class w.container "ot-autocomplete-error" true
            );
            if not (has_focus w) then leave w
          );
          Lwt.return_unit
        )
    )
  )

(* -- Events ------------------------------------------------------ *)

(* The text may be the one of a suggestion that is not known yet: [search] then
   calls [leave]. *)
let%client leave_after_search w =
  if edited w && w.search_state = Delayed then search w;
  if edited w && w.search_state <> Idle then show w [] else leave w

let%client on_input w = highlight w None; search ~delay:w.delay w

let%client on_focus w =
  if edited w || (w.min_length = 0 && text w = "") then search w

let%client on_blur w =
  (* It keeps the focus if the user only goes to another window. *)
  if not (has_focus w) then leave_after_search w

(* [keyCode] is not the one of the key when an input method uses it to compose
   a character, for example Enter to accept a Japanese word. *)
let%client on_keydown w ev =
  let move step =
    Dom.preventDefault ev;
    if is_open w
    then (
      (* The list must not change while the user moves in it. *)
      stop_search w;
      let n = Array.length w.items in
      let position =
        match w.highlighted with
        | Some i -> (i + step + n) mod n
        | None -> if step > 0 then 0 else n - 1
      in
      highlight w (Some position)
    )
    else search w
  in
  match ev##.keyCode, w.highlighted with
  | 40 (* down *), _ -> move 1
  | 38 (* up *), _ -> move (-1)
  | 13 (* enter *), Some i ->
      Dom.preventDefault ev;
      select w (fst w.items.(i))
  | 13, None -> if edited w then (Dom.preventDefault ev; validate w)
  | 9 (* tab *), Some i -> select w (fst w.items.(i))
  | 27 (* escape *), _ ->
      if is_open w || w.search_state <> Idle
      then (
        Dom.preventDefault ev;
        (* It must not close the popup that contains the widget. *)
        Dom_html.stopPropagation ev;
        close w
      )
  | _ -> ()

(* Calls [f] at each occurrence of [event], as long as the input exists. *)
let%client on_event w event f =
  Eliom.Lib.Dom_reference.retain w.input ~keep:(React.E.map f event)

let%client new_id =
  let last = ref 0 in
  fun () ->
    incr last;
    Printf.sprintf "ot-autocomplete-%d" !last

let%client bind events target f =
  Lwt.async (fun () ->
      events target (fun ev (_ : unit Lwt.t) -> f ev; Lwt.return_unit)
  )

let%client setup w =
  let list = To_dom.of_ul w.list in
  let id = new_id () in
  list##.id := Js.string id;
  set_attribute w.input "aria-controls" id;
  bind Lwt_js_events.inputs w.input (fun _ -> on_input w);
  bind Lwt_js_events.keydowns w.input (on_keydown w);
  bind Lwt_js_events.focuses w.input (fun _ -> on_focus w);
  bind Lwt_js_events.blurs w.input (fun _ -> on_blur w);
  bind Lwt_js_events.mousedowns list (fun ev ->
      (* A click on a suggestion must not take the focus. *)
      Dom.preventDefault ev;
      (* The suggestion must not be replaced before the end of the click. *)
      stop_search w
  );
  (* The page left by the user may be displayed again. *)
  on_event w (Eliom.Client.Page_status.Events.inactive ()) (fun () -> reset w
  );
  (* The user may have typed a text before the client program starts. *)
  let typed = text w in
  if typed <> w.value_text
  then (
    set_text w w.value_text;
    w.input##.value := Js.string typed
  );
  if has_focus w
  then on_focus w
  else if edited w
  then (
    search w;
    (* Not now, because the rest of the page may not be initialised yet. *)
    Lwt.async (fun () ->
        let* () = Lwt_js.sleep 0. in
        on_blur w; Lwt.return_unit
    )
  )

(* The arguments that have the same meaning for one or several values *)
let%client create
    ~container
    ~input
    ~list
    ~delay
    ~min_length
    ~of_string
    ~render
    ~to_string
    ~search
    ~suggested
    ~choose
    ~clear
    ~value_text =
  { container = To_dom.of_element container
  ; input = To_dom.of_input input
  ; list
  ; delay
  ; min_length
  ; to_string
  ; of_string = Option.value ~default:(fun _ -> None) of_string
  ; render = Option.value ~default:(fun x -> [D.txt (to_string x)]) render
  ; search
  ; suggested
  ; choose
  ; clear
  ; value_text
  ; items = [||]
  ; highlighted = None
  ; request = 0
  ; search_state = Idle
  }

let%shared container ~a contents =
  D.div
    ~a:
      (D.a_class ["ot-autocomplete"] :: (a :> Html_types.div_attrib attrib list))
    contents

let%shared input_and_list ~a_inp ~list_label text =
  ( D.Raw.input
      ~a:
        (D.a_class ["ot-autocomplete-input"]
        :: D.a_value text :: D.a_autocomplete `Off :: D.a_role ["combobox"]
        :: D.a_aria "autocomplete" ["list"]
        :: D.a_aria "expanded" ["false"]
        :: (a_inp :> Html_types.input_attrib attrib list)
        )
      ()
  , D.ul
      ~a:
        [ D.a_class ["ot-autocomplete-list"]
        ; D.a_role ["listbox"]
        ; D.a_aria "label" [list_label]
        ]
      [] )

(* The client fragments are unsafe because a safe one would make the type of the
   values monomorphic. *)

(* -- Input with one value ---------------------------------------- *)

let%client setup_one
    create
    ~to_string
    ((signal : _ React.S.t), (set : ?step:React.step -> _ -> unit)) =
  let value_text = function None -> "" | Some x -> to_string x in
  let w =
    create
      ~suggested:(fun _ -> true)
      ~choose:(fun x -> set (Some x))
      ~clear:(fun () -> set None)
      ~value_text:(value_text (React.S.value signal))
  in
  on_event w (React.S.changes signal) (fun value ->
      set_text w (value_text value);
      close w
  );
  setup w

let%shared make
    ?(a = [])
    ?(a_inp = [])
    ?(delay = 0.3)
    ?(min_length = 1)
    ?(list_label = "Suggestions")
    ?(equal : ('a -> 'a -> bool) Eliom.Shared.Value.t option)
    ?(of_string : (string -> 'a option) Eliom.Client_value.t option)
    ?(render :
       ('a -> Html_types.div_content elt list) Eliom.Client_value.t option
       )
    ?(value : 'a option)
    ~(to_string : ('a -> string) Eliom.Shared.Value.t)
    (search : (string -> 'a list Lwt.t) Eliom.Client_value.t) =
  let eq =
    Option.map
      (fun equal ->
        [%shared.unsafe Option.equal (Eliom.Shared.Value.local ~%equal)]
      )
      equal
  in
  let signal, set = Eliom.Shared.React.S.create ?eq value in
  let input, list =
    input_and_list ~a_inp ~list_label
      (Option.fold ~none:"" ~some:(Eliom.Shared.Value.local to_string) value)
  in
  let container = container ~a [input; list] in
  ignore
    [%client.unsafe
      ( setup_one ~to_string:~%to_string
          (create ~container:~%container ~input:~%input ~list:~%list
             ~delay:~%delay ~min_length:~%min_length ~of_string:~%of_string
             ~render:~%render ~to_string:~%to_string ~search:~%search
          )
          (~%signal, ~%set)
        : unit
      )];
  container, input, (signal, set)

(* -- Input with several values ----------------------------------- *)

let%client remove
    ~equal
    ~input
    ((signal : _ list React.S.t), (set : ?step:React.step -> _ list -> unit))
    x =
  set (List.filter (fun y -> not (equal x y)) (React.S.value signal));
  (To_dom.of_input input)##focus

let%shared chosen_value
    ~to_string
    ~(remove : ('a -> unit) Eliom.Client_value.t)
    ~remove_label
    (x : 'a) =
  let text = to_string x in
  F.li
    ~a:[F.a_class ["ot-autocomplete-value"]]
    [ F.txt text
    ; F.button
        ~a:
          [ F.a_class ["ot-autocomplete-remove"]
          ; F.a_button_type `Button
          ; F.a_title remove_label
          ; F.a_aria "label" [remove_label; text]
          ; F.a_onclick [%client.unsafe fun _ -> ~%remove ~%x]
          ]
        [F.txt "\u{d7}"]
    ]

let%client setup_multiple
    create
    ~equal
    ~max
    ((signal : _ list React.S.t), (set : ?step:React.step -> _ list -> unit)) =
  let chosen x = List.exists (equal x) (React.S.value signal) in
  let w =
    create
      ~suggested:(fun x -> not (chosen x))
      ~choose:(fun x -> if not (chosen x) then set (React.S.value signal @ [x]))
      ~clear:ignore ~value_text:""
  in
  let read_only = Js.to_bool w.input##.readOnly in
  let check_max values =
    match max with
    | None -> ()
    | Some max ->
        let full = List.compare_length_with values max >= 0 in
        set_class w.container "ot-autocomplete-full" full;
        w.input##.readOnly := Js.bool (full || read_only);
        (* The user could not erase it. *)
        if full then set_text w ""
  in
  check_max (React.S.value signal);
  on_event w (React.S.changes signal) (fun values ->
      check_max values;
      close w;
      if has_focus w || edited w then on_focus w
  );
  setup w;
  bind Lwt_js_events.keydowns w.input (fun ev ->
      (* [repeat]: the user is erasing the text with the key held down. *)
      if
        ev##.keyCode = 8 (* backspace *)
        && text w = ""
        && not (Js.to_bool ev##.repeat)
      then
        match List.rev (React.S.value signal) with
        | [] -> ()
        | _ :: rest -> set (List.rev rest)
  )

let%shared make_multiple
    ?(a = [])
    ?(a_inp = [])
    ?(delay = 0.3)
    ?(min_length = 1)
    ?(list_label = "Suggestions")
    ?(max : int option)
    ?(remove_label = "Remove")
    ?(equal : ('a -> 'a -> bool) Eliom.Shared.Value.t option)
    ?(of_string : (string -> 'a option) Eliom.Client_value.t option)
    ?(render :
       ('a -> Html_types.div_content elt list) Eliom.Client_value.t option
       )
    ?(value : 'a list = [])
    ~(to_string : ('a -> string) Eliom.Shared.Value.t)
    (search : (string -> 'a list Lwt.t) Eliom.Client_value.t) =
  let equal =
    match equal with Some equal -> equal | None -> [%shared.unsafe ( = )]
  in
  let signal, set =
    Eliom.Shared.React.S.create
      ~eq:[%shared.unsafe List.equal (Eliom.Shared.Value.local ~%equal)]
      value
  in
  let input, list = input_and_list ~a_inp ~list_label "" in
  let remove =
    [%client.unsafe remove ~equal:~%equal ~input:~%input (~%signal, ~%set)]
  in
  (* A reactive list keeps the elements of the other values when one is added:
     the user may be clicking on the button of one of them. *)
  let values =
    Eliom.Shared.ReactiveData.RList.map
      [%shared.unsafe
        chosen_value
          ~to_string:(Eliom.Shared.Value.local ~%to_string)
          ~remove:~%remove ~remove_label:~%remove_label]
      (Eliom.Shared.ReactiveData.RList.from_signal ~eq:equal signal)
  in
  let container =
    container
      ~a:
        (F.a_class ["ot-autocomplete-multiple"]
        :: (a :> Html_types.div_attrib attrib list)
        )
      [R.ul ~a:[F.a_class ["ot-autocomplete-values"]] values; input; list]
  in
  ignore
    [%client.unsafe
      ( setup_multiple ~equal:~%equal ~max:~%max
          (create ~container:~%container ~input:~%input ~list:~%list
             ~delay:~%delay ~min_length:~%min_length ~of_string:~%of_string
             ~render:~%render ~to_string:~%to_string ~search:~%search
          )
          (~%signal, ~%set)
        : unit
      )];
  container, input, (signal, set)
