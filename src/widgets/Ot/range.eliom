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

[%%shared.start] (* shared by default, override as necessary *)

open Eliom.Content.Html
open Eliom.Shared.React.S.Infix
open%client Js_of_ocaml

(* The value after [v] or before it, in the circular list of the values from
   [lb] to [ub - 1] *)
let next ~lb ~ub v = if v >= ub - 1 then lb else v + 1
let previous ~lb ~ub v = if v <= lb then ub - 1 else v - 1

(* [name] is the name for screen readers, if [text] is not enough. Tab only goes to
   the value. *)
let button ~class_ ~name ~text onclick =
  D.div
    ~a:
      (F.a_class [class_] :: F.a_role ["button"] :: F.a_tabindex (-1)
     :: F.a_onclick onclick :: Lib.aria_label name
      )
    [F.txt text]

(* This element stays the same when the value changes: otherwise it would lose the
   focus *)
let display_value ~label ~text ~lb ~ub value =
  let text =
    value
    >|= [%shared
          fun v ->
            (* The texts of the values, from [lb] to [ub - 1] *)
            match ~%text with
            | Some a -> a.(v - ~%lb)
            | None -> string_of_int v]
  in
  D.div
    ~a:
      (F.a_class ["ot-r-value"] :: F.a_tabindex 0 :: F.a_role ["spinbutton"]
      :: F.a_aria "valuemin" [string_of_int lb]
      :: F.a_aria "valuemax" [string_of_int (ub - 1)]
      :: R.a_aria "valuenow" (value >|= [%shared fun v -> [string_of_int v]])
      :: R.a_aria "valuetext" (text >|= [%shared fun text -> [text]])
      :: Lib.aria_label label
      )
    [R.txt text]

let make
    ?(txt_up = "up")
    ?(txt_down = "down")
    ?f
    ?(lb = 0)
    ?label
    ?label_up
    ?label_down
    ub =
  assert (ub > lb);
  let value, set_value = Eliom.Shared.React.S.create lb
  and text =
    Option.map (fun f -> Array.init (ub - lb) (fun i -> f (i + lb))) f
  in
  let go_up =
    [%client
      ( fun () -> ~%set_value (next ~lb:~%lb ~ub:~%ub (React.S.value ~%value))
        : unit -> unit
      )]
  and go_down =
    [%client
      ( fun () ->
          ~%set_value (previous ~lb:~%lb ~ub:~%ub (React.S.value ~%value))
        : unit -> unit
      )]
  in
  let up =
    button ~class_:"ot-r-up" ~name:label_up ~text:txt_up
      [%client fun _ -> ~%go_up ()]
  and down =
    button ~class_:"ot-r-down" ~name:label_down ~text:txt_down
      [%client fun _ -> ~%go_down ()]
  in
  let elt =
    D.div
      ~a:[F.a_class ["ot-range"]]
      [up; display_value ~label ~text ~lb ~ub value; down]
  in
  ignore
    [%client
      ( let open Dom_html.Keyboard_code in
        let bind_button button =
          let button = To_dom.of_element button in
          Lib.bind_keys button (fun _ key ->
              match key with
              | Enter | Space -> Some (fun () -> button##click)
              | _ -> None
          )
        in
        bind_button ~%up;
        bind_button ~%down;
        (* On the whole widget: a click gives the focus to a button *)
        Lib.bind_keys (To_dom.of_element ~%elt) (fun _ key ->
            match key with
            | ArrowUp -> Some ~%go_up
            | ArrowDown -> Some ~%go_down
            | Home -> Some (fun () -> ~%set_value ~%lb)
            | End -> Some (fun () -> ~%set_value (~%ub - 1))
            | _ -> None
        )
        : unit
      )];
  elt, value
