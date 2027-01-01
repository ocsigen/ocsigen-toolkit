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

(* The two positions are the radio buttons of a group. They are the same elements
   when the state changes: otherwise they would lose the focus. *)
let position ~side ~text ~is_up (up, set_up) =
  let active = up >|= [%shared fun up -> up = ~%is_up] in
  D.div
    ~a:
      [ R.a_class
          (active
          >|= [%shared
                fun active ->
                  [(if active then "ot-active" else "ot-inactive"); ~%side]]
          )
      ; F.a_role ["radio"]
      ; R.a_aria "checked"
          (active >|= [%shared fun active -> [string_of_bool active]])
      ; (* Tab only goes to the current position *)
        R.a_tabindex
          (active >|= [%shared fun active -> if active then 0 else -1])
      ; F.a_onclick [%client fun _ -> ~%set_up ~%is_up]
      ]
    [F.txt text]

let%client bind_keys ~set_up ~is_up ~other elt =
  Lib.bind_keys (To_dom.of_element elt) (fun _ key ->
      let open Dom_html.Keyboard_code in
      match key with
      | Space -> Some (fun () -> set_up is_up)
      | ArrowUp | ArrowDown | ArrowLeft | ArrowRight ->
          Some
            (fun () ->
              set_up (not is_up);
              (To_dom.of_element other)##focus
            )
      | _ -> None
  )

let make
    ?(init_up = false)
    ?(up_txt = "up")
    ?(down_txt = "down")
    ?label
    ?(update : bool React.E.t Eliom.Client_value.t option)
    () =
  let ((up, set_up) as state) = Eliom.Shared.React.S.create init_up in
  let up_elt = position ~side:"ot-up" ~text:up_txt ~is_up:true state
  and down_elt = position ~side:"ot-down" ~text:down_txt ~is_up:false state in
  let elt =
    D.div
      [ F.div
          ~a:
            (F.a_class ["ot-toggle"] :: F.a_role ["radiogroup"]
           :: Lib.aria_label label
            )
          [up_elt; down_elt]
      ]
  in
  ignore
    [%client
      ( let set_up up = ~%set_up up in
        bind_keys ~set_up ~is_up:true ~other:~%down_elt ~%up_elt;
        bind_keys ~set_up ~is_up:false ~other:~%up_elt ~%down_elt
        : unit
      )];
  ( match update with
  | Some update ->
      ignore
      @@ [%client
           ( Eliom.Lib.Dom_reference.retain (To_dom.of_element ~%elt)
               ~keep:(React.E.map (fun up -> ~%set_up up) ~%update)
             : unit
           )]
  | None -> ()
  );
  elt, up
