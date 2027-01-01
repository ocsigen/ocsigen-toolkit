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

open Eliom.Content.Html
open Eliom.Shared.React.S.Infix
open%client Js_of_ocaml

let hsv_to_rgb h s v =
  let h = float_of_int h in
  let c = v *. s in
  let h1 = h /. 60. in
  let x = c *. (1. -. abs_float (mod_float h1 2. -. 1.)) in
  let m = v -. c in
  let r, g, b =
    match h1 with
    | _ when h1 < 1. -> c, x, 0.
    | _ when h1 < 2. -> x, c, 0.
    | _ when h1 < 3. -> 0., c, x
    | _ when h1 < 4. -> 0., x, c
    | _ when h1 < 5. -> x, 0., c
    | _ when h1 <= 6. -> c, 0., x
    | _ -> 0., 0., 0.
  in
  255. *. (r +. m), 255. *. (g +. m), 255. *. (b +. m)

let rgb_to_css (r, g, b) =
  Printf.sprintf "rgb(%d, %d, %d)" (int_of_float r) (int_of_float g)
    (int_of_float b)

(* The bar and the square have a finite number of cells. The current color is not
   always the one of a cell: the mark is on the nearest one. *)

(* The nearest of [dim] values that divide the interval from 0 to 1 *)
let nearest dim x = Float.to_int (Float.round (x *. float_of_int dim))
let clamp first last n = max first (min last n)

(* The bar: the hues, on a circle *)

let hue_count = 111
let exact_hue_of_cell i = float_of_int i *. (360. /. float_of_int hue_count)
let hue_of_cell i = int_of_float (exact_hue_of_cell i)

(* From 0 to 359 *)
let degrees hue = ((hue mod 360) + 360) mod 360

let cell_of_hue hue =
  nearest hue_count (float_of_int (degrees hue) /. 360.) mod hue_count

(* The square: the value grows from left to right (column [x]), and the saturation
   from top to bottom (row [y]). The cells are numbered row by row. *)

let dim = 51
let value_of_column x = 1. -. (float_of_int (dim - 1 - x) /. float_of_int dim)
let column_of_value v = dim - 1 - clamp 0 (dim - 1) (nearest dim (1. -. v))
let saturation_of_row y = float_of_int y /. float_of_int dim
let row_of_saturation s = clamp 0 (dim - 1) (nearest dim s)

let cell_of_color (_, saturation, value) =
  (dim * row_of_saturation saturation) + column_of_value value

let color_of_cell i = saturation_of_row (i / dim), value_of_column (i mod dim)

let background hue i =
  let saturation, value = color_of_cell i in
  rgb_to_css (hsv_to_rgb (degrees hue) saturation value)

(* Display *)

let selected_class = "ot-color-picker-selected-cell"

let cell class_ ~selected style =
  F.div
    ~a:
      [ F.a_class (if selected then [class_; selected_class] else [class_])
      ; F.a_style style
      ]
    []

let hue_cells (hue, _, _) =
  let selected = cell_of_hue hue in
  List.init hue_count (fun i ->
      cell "ot-color-picker-hue-picker-cell" ~selected:(i = selected)
        (Printf.sprintf "background-color: hsl(%.3f, 100%%, 50%%)"
           (exact_hue_of_cell i)
        )
  )

(**
  * TODO: use a CSS3 gradient in each cell to make the grid look smoother
  *)
let color_rows ((hue, _, _) as color) =
  let selected = cell_of_color color in
  List.init dim (fun y ->
      F.div
        ~a:[F.a_class ["ot-color-picker-sl-picker-row"]]
        (List.init dim (fun x ->
             let i = (dim * y) + x in
             cell "ot-color-picker-sl-picker-cell" ~selected:(i = selected)
               (Printf.sprintf
                  "display: inline-block; background-color: %s; height: 100%%"
                  (background hue i)
               )
         )
        )
  )

(* The bar and the square are sliders for screen readers. The square changes two
   values: [valuenow] is only the second one, [valuetext] has both. *)
let slider class_ ~label ~max ~now ~text cells =
  D.div
    ~a:
      [ F.a_class [class_]
      ; F.a_tabindex 0
      ; F.a_role ["slider"]
      ; F.a_aria "label" [label]
      ; F.a_aria "valuemin" ["0"]
      ; F.a_aria "valuemax" [string_of_int max]
      ; R.a_aria "valuenow" (now >|= [%shared fun n -> [string_of_int n]])
      ; R.a_aria "valuetext" (text >|= [%shared fun text -> [text]])
      ]
    cells

let percent x = Float.to_int (Float.round (100. *. x))

(* Mouse, finger and keyboard *)

let%client cells_of picker class_ =
  Array.of_list
    (Dom.list_of_nodeList (picker##querySelectorAll (Js.string ("." ^ class_))))

(* Calls [f] with the number of the cell under the mouse *)
let%client bind_mouse picker cells f =
  let handler ev =
    Js.Opt.iter ev##.target (fun target ->
        Array.iteri
          (fun i cell -> if Js.strict_equals cell target then f i)
          cells
    );
    Js._true
  in
  ignore
    ( Dom_html.addEventListener picker Dom_html.Event.mousedown
        (Dom_html.handler handler) Js._false
      : Dom_html.event_listener_id
    )

let%client bind ~hue_picker ~color_picker ~color ~set =
  let hue_cells = cells_of hue_picker "ot-color-picker-hue-picker-cell"
  and color_cells = cells_of color_picker "ot-color-picker-sl-picker-cell" in
  (* Only the cells that change are modified: there are too many of them to draw
     them again while a key is held down, and the focus would be lost *)
  let shown = ref (React.S.value color) in
  let move_mark cells previous current =
    if previous <> current
    then (
      cells.(previous)##.classList##remove (Js.string selected_class);
      cells.(current)##.classList##add (Js.string selected_class)
    )
  in
  let show ((hue, _, _) as color) =
    let ((previous_hue, _, _) as previous) = !shown in
    shown := color;
    move_mark hue_cells (cell_of_hue previous_hue) (cell_of_hue hue);
    move_mark color_cells (cell_of_color previous) (cell_of_color color);
    if hue <> previous_hue
    then
      Array.iteri
        (fun i cell ->
          cell##.style##.backgroundColor := Js.string (background hue i)
        )
        color_cells
  in
  Eliom.Lib.Dom_reference.retain hue_picker ~keep:(React.S.map show color);
  let set_hue i =
    let _, saturation, value = React.S.value color in
    set (hue_of_cell i, saturation, value)
  in
  bind_mouse hue_picker hue_cells set_hue;
  bind_mouse color_picker color_cells (fun i ->
      let hue, _, _ = React.S.value color in
      let saturation, value = color_of_cell i in
      set (hue, saturation, value)
  );
  (* The arrows move the mark on the screen: in a right-to-left page, the first
     cells are on the right *)
  let steps picker ev =
    let step = if Js.to_bool ev##.shiftKey then 10 else 1 in
    step, if Lib.is_right_to_left picker then -step else step
  in
  Lib.bind_keys hue_picker (fun ev key ->
      let step, right = steps hue_picker ev in
      let move n =
        Some
          (fun () ->
            let hue, _, _ = React.S.value color in
            set_hue ((cell_of_hue hue + n + hue_count) mod hue_count)
          )
      in
      let open Dom_html.Keyboard_code in
      match key with
      | ArrowRight -> move right
      | ArrowLeft -> move (-right)
      | ArrowUp -> move step
      | ArrowDown -> move (-step)
      | PageUp -> move 10
      | PageDown -> move (-10)
      | Home -> Some (fun () -> set_hue 0)
      | End -> Some (fun () -> set_hue (hue_count - 1))
      | _ -> None
  );
  Lib.bind_keys color_picker (fun ev key ->
      let step, right = steps color_picker ev in
      (* Only one of the two values changes, and none of them at the edges *)
      let move_to_column f =
        Some
          (fun () ->
            let hue, saturation, value = React.S.value color in
            let x = column_of_value value in
            let x' = clamp 0 (dim - 1) (f x) in
            if x' <> x then set (hue, saturation, value_of_column x')
          )
      and move_to_row f =
        Some
          (fun () ->
            let hue, saturation, value = React.S.value color in
            let y = row_of_saturation saturation in
            let y' = clamp 0 (dim - 1) (f y) in
            if y' <> y then set (hue, saturation_of_row y', value)
          )
      in
      let open Dom_html.Keyboard_code in
      match key with
      | ArrowRight -> move_to_column (( + ) right)
      | ArrowLeft -> move_to_column (( + ) (-right))
      | Home -> move_to_column (fun _ -> 0)
      | End -> move_to_column (fun _ -> dim - 1)
      | ArrowDown -> move_to_row (( + ) step)
      | ArrowUp -> move_to_row (( + ) (-step))
      | PageDown -> move_to_row (( + ) 10)
      | PageUp -> move_to_row (( + ) (-10))
      | _ -> None
  )

let make
    ?(a : [< Html_types.div_attrib > `Class] attrib list = [])
    ?(hsv = 255, 1.0, 0.0)
    ?(update = [%client (React.E.never : (int * float * float) React.E.t)])
    ?(labels = "Hue", "Saturation", "Value")
    () =
  let hue_label, saturation_label, value_label = labels in
  let color, set_color = Eliom.Shared.React.S.create hsv in
  let hue_picker =
    slider "ot-color-picker-hue-picker" ~label:hue_label ~max:359
      ~now:(color >|= [%shared fun (hue, _, _) -> degrees hue])
      ~text:
        (color
        >|= [%shared fun (hue, _, _) -> Printf.sprintf "%d°" (degrees hue)]
        )
      (hue_cells hsv)
  and color_picker =
    slider "ot-color-picker-sl-picker"
      ~label:(Printf.sprintf "%s, %s" saturation_label value_label)
      ~max:100
      ~now:(color >|= [%shared fun (_, _, value) -> percent value])
      ~text:
        (color
        >|= [%shared
              fun (_, saturation, value) ->
                Printf.sprintf "%s %d%%, %s %d%%" ~%saturation_label
                  (percent saturation) ~%value_label (percent value)]
        )
      (color_rows hsv)
  in
  let elt =
    D.div
      [ F.div
          ~a:
            (F.a_class ["ot-color-picker"]
            :: (a :> Html_types.div_attrib attrib list)
            )
          [hue_picker; color_picker]
      ]
  in
  ignore
    [%client
      ( bind ~hue_picker:(To_dom.of_element ~%hue_picker)
          ~color_picker:(To_dom.of_element ~%color_picker) ~color:~%color
          ~set:(fun color -> ~%set_color color
        );
        (* /!\ How to avoid the effectful signal ? *)
        Eliom.Lib.Dom_reference.retain (To_dom.of_element ~%elt)
          ~keep:(React.E.map (fun color -> ~%set_color color) ~%update)
        : unit
      )];
  elt, color
