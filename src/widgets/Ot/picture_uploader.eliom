[%%shared
(* Ocsigen
 * http://www.ocsigen.org
 *
 * Copyright (C) 2015 BeSport, Julien Sagot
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
open Js_of_ocaml]

[%%client open Js_of_ocaml_lwt]
[%%client open Lwt.Syntax]
[%%shared open Eliom.Content.Html]
[%%shared open Eliom.Content.Html.F]

type%shared ('a, 'b) service =
  ( unit
  , 'a * ((float * float * float * float) option * Eliom.Lib.file_info)
  , Eliom.Service.post
  , Eliom.Service.non_att
  , Eliom.Service.co
  , Eliom.Service.non_ext
  , Eliom.Service.reg
  , [`WithoutSuffix]
  , unit
  , [`One of 'a Eliom.Parameter.ocaml] Eliom.Parameter.param_name
    * ( [`One of (float * float * float * float) option Eliom.Parameter.ocaml]
        Eliom.Parameter.param_name
      * [`One of Eliom.Lib.file_info] Eliom.Parameter.param_name
      )
  , 'b Eliom.Service.ocaml
  )
  Eliom.Service.t

let%client process_file (input : Dom_html.inputElement Js.t) callback =
  (* Since js_of_ocaml 6.4, inputElement##.files is a nullable [Js.opt]. *)
  Js.Opt.case
    (Js.Opt.bind input##.files (fun files -> files##(item 0)))
    (fun () -> Lwt.return_unit)
    (fun x -> callback x)

let%client file_reader file callback =
  let reader = new%js File.fileReader in
  let () =
    reader##.onload :=
      Dom.handler (fun e ->
          Js.Opt.case e##.target
            (fun () -> Js.bool false)
            (fun target ->
              let result = File.CoerceTo.string target##.result in
              Js.Opt.case result
                (fun () -> Js.bool false)
                (fun blob -> callback blob; Js.bool false)
            )
      )
  in
  let () = reader##readAsDataURL file in
  ()

let%client on_animation_frame f =
  let last = ref None in
  fun x ->
    if !last = None
    then
      ignore
        (Dom_html.window##requestAnimationFrame
           (Js.wrap_callback (fun _ ->
                match !last with
                | None -> assert false
                | Some x ->
                    last := None;
                    f x
            )
           )
        );
    last := Some x

(* The size of the picture on the screen. If it is not displayed, for example in a
   hidden form, its own size: only the proportions matter then. 0 if it is
   unknown. *)
let%client picture_size (image : Dom_html.element Js.t) =
  let box = image##getBoundingClientRect in
  let width = Js.to_float box##.right -. Js.to_float box##.left
  and height = Js.to_float box##.bottom -. Js.to_float box##.top in
  if width > 0. && height > 0.
  then width, height
  else
    Js.Opt.case
      (Dom_html.CoerceTo.img image)
      (fun () -> 0., 0.)
      (fun img -> float img##.naturalWidth, float img##.naturalHeight)

(* 0 if [total] is unknown *)
let%client percent x total = if total > 0. then 100. *. x /. total else 0.

[%%shared
type crop_names =
  { n_area : string
  ; n_top : string
  ; n_right : string
  ; n_bottom : string
  ; n_left : string
  }

let default_crop_names =
  { n_area = "Crop area"
  ; n_top = "Top edge"
  ; n_right = "Right edge"
  ; n_bottom = "Bottom edge"
  ; n_left = "Left edge"
  }]

let%shared cropper
    ~(image : Dom_html.element Js.t Eliom.Client_value.t)
    ?(ratio : float option)
    ?(names = default_crop_names)
    () =
  let left, set_left = Eliom.Shared.React.S.create 0. in
  let right, set_right = Eliom.Shared.React.S.create 0. in
  let top, set_top = Eliom.Shared.React.S.create 0. in
  let bottom, set_bottom = Eliom.Shared.React.S.create 0. in
  (* In one step: the area is not valid between two changes *)
  let set_sides =
    [%client
      ( fun ~top ~right ~bottom ~left ->
          let step = React.Step.create () in
          ~%set_top ~step top;
          ~%set_right ~step right;
          ~%set_bottom ~step bottom;
          ~%set_left ~step left;
          React.Step.execute step
        : top:float -> right:float -> bottom:float -> left:float -> unit
      )]
  in
  (* Tab goes to the area, then to its four edges, when there is a picture *)
  let has_picture, set_has_picture = Eliom.Shared.React.S.create false in
  let tabindex =
    Eliom.Shared.React.S.map [%shared fun b -> if b then 0 else -1] has_picture
  in
  let mk_controller ?(a = []) style =
    D.div ~a:(a_class ["ot-pup-ctrl"; "ot-pup-ctrl-" ^ style] :: a) []
  in
  (* The edges are sliders for screen readers. Their value is their distance to the
     left or to the bottom of the picture, in percent: Right and Up increase
     it. *)
  let mk_edge ~name ~orientation style value =
    let value =
      Eliom.Shared.React.S.map
        [%shared fun x -> [Printf.sprintf "%.0f" x]]
        value
    in
    mk_controller style
      ~a:
        [ a_role ["slider"]
        ; R.a_tabindex tabindex
        ; a_aria "label" [name]
        ; a_aria "orientation" [orientation]
        ; a_aria "valuemin" ["0"]
        ; a_aria "valuemax" ["100"]
        ; R.a_aria "valuenow" value
        ; R.a_aria "valuetext"
            (Eliom.Shared.React.S.map
               [%shared List.map (fun x -> x ^ "%")]
               value
            )
        ]
  in
  let from_other_side x =
    Eliom.Shared.React.S.map [%shared fun x -> 100. -. x] x
  in
  let t_c =
    mk_edge "t" ~name:names.n_top ~orientation:"vertical" (from_other_side top)
  in
  let tr_c = mk_controller "tr" in
  let r_c =
    mk_edge "r" ~name:names.n_right ~orientation:"horizontal"
      (from_other_side right)
  in
  let br_c = mk_controller "br" in
  let b_c = mk_edge "b" ~name:names.n_bottom ~orientation:"vertical" bottom in
  let bl_c = mk_controller "bl" in
  let l_c = mk_edge "l" ~name:names.n_left ~orientation:"horizontal" left in
  let tl_c = mk_controller "tl" in
  let mk_filter style =
    D.div ~a:[a_class ["ot-pup-fltr"; "ot-pup-fltr-" ^ style]] []
  in
  let t_f = mk_filter "t" in
  let tr_f = mk_filter "tr" in
  let r_f = mk_filter "r" in
  let br_f = mk_filter "br" in
  let b_f = mk_filter "b" in
  let bl_f = mk_filter "bl" in
  let l_f = mk_filter "l" in
  let tl_f = mk_filter "tl" in
  (* Moves the area, as the area itself. Chromium sends a touch to the closest
     element that can be clicked, and never to one that contains it: without this
     element, a finger in the middle of a small area moved an edge. *)
  let middle = D.div ~a:[a_class ["ot-pup-middle"]] [] in
  let crop =
    D.div
      ~a:
        [ a_class ["ot-pup-ctrls"]
        ; a_role ["group"]
        ; R.a_tabindex tabindex
        ; a_aria "label" [names.n_area]
        ]
      [middle; t_c; tr_c; r_c; br_c; b_c; bl_c; l_c; tl_c]
  in
  let _ =
    [%client
      ( let open Lwt_js_events in
        let crop = To_dom.of_element ~%crop in
        let t_f = To_dom.of_element ~%t_f in
        let tr_f = To_dom.of_element ~%tr_f in
        let r_f = To_dom.of_element ~%r_f in
        let br_f = To_dom.of_element ~%br_f in
        let b_f = To_dom.of_element ~%b_f in
        let bl_f = To_dom.of_element ~%bl_f in
        let l_f = To_dom.of_element ~%l_f in
        let tl_f = To_dom.of_element ~%tl_f in
        let x = ref 0. in
        let y = ref 0. in
        Eliom.Lib.Dom_reference.retain crop
          ~keep:
            (React.S.map
               ( on_animation_frame @@ fun x ->
                 let top = Js.string (Printf.sprintf "%g%%" x) in
                 let () = t_f##.style##.height := top in
                 let () = tr_f##.style##.height := top in
                 let () = tl_f##.style##.height := top in
                 let () = l_f##.style##.top := top in
                 let () = r_f##.style##.top := top in
                 crop##.style##.top := top
               )
               ~%top
            );
        Eliom.Lib.Dom_reference.retain crop
          ~keep:
            (React.S.map
               ( on_animation_frame @@ fun x ->
                 let bottom = Js.string (Printf.sprintf "%g%%" x) in
                 let () = b_f##.style##.height := bottom in
                 let () = br_f##.style##.height := bottom in
                 let () = bl_f##.style##.height := bottom in
                 let () = l_f##.style##.bottom := bottom in
                 let () = r_f##.style##.bottom := bottom in
                 crop##.style##.bottom := bottom
               )
               ~%bottom
            );
        Eliom.Lib.Dom_reference.retain crop
          ~keep:
            (React.S.map
               ( on_animation_frame @@ fun x ->
                 let right = Js.string (Printf.sprintf "%g%%" x) in
                 let () = r_f##.style##.width := right in
                 let () = tr_f##.style##.width := right in
                 let () = br_f##.style##.width := right in
                 let () = t_f##.style##.right := right in
                 let () = b_f##.style##.right := right in
                 crop##.style##.right := right
               )
               ~%right
            );
        Eliom.Lib.Dom_reference.retain crop
          ~keep:
            (React.S.map
               ( on_animation_frame @@ fun x ->
                 let left = Js.string (Printf.sprintf "%g%%" x) in
                 let () = l_f##.style##.width := left in
                 let () = tl_f##.style##.width := left in
                 let () = bl_f##.style##.width := left in
                 let () = t_f##.style##.left := left in
                 let () = b_f##.style##.left := left in
                 crop##.style##.left := left
               )
               ~%left
            );
        (* Makes the area larger by [delta] percent, or smaller if it is negative.
           [t], [r], [b] and [l] are the parts of [delta] that go to the top, to the
           right, to the bottom and to the left. It stops at the end of the
           picture, or when the area is only one percent wide or high. *)
        let resize (t, r, b, l) delta =
          let top = React.S.value ~%top
          and right = React.S.value ~%right
          and bottom = React.S.value ~%bottom
          and left = React.S.value ~%left in
          let limit =
            List.fold_left
              (fun limit (room, share) ->
                if share > 0. then min limit (max 0. room /. share) else limit
              )
              (abs_float delta)
              ( if delta > 0.
                then [top, t; right, r; bottom, b; left, l]
                else [99. -. left -. right, l +. r; 99. -. top -. bottom, t +. b]
              )
          in
          if limit > 0.
          then
            let delta = if delta > 0. then limit else -.limit in
            (* [max], because of the rounding *)
            ~%set_sides
              ~top:(max 0. (top -. (t *. delta)))
              ~right:(max 0. (right -. (r *. delta)))
              ~bottom:(max 0. (bottom -. (b *. delta)))
              ~left:(max 0. (left -. (l *. delta)))
        in
        let one_side = function
          | `T -> 1., 0., 0., 0.
          | `R -> 0., 1., 0., 0.
          | `B -> 0., 0., 1., 0.
          | `L -> 0., 0., 0., 1.
        in
        let update_top dy = resize (one_side `T) (-.dy) in
        let update_right dx = resize (one_side `R) dx in
        let update_bottom dy = resize (one_side `B) dy in
        let update_left dx = resize (one_side `L) (-.dx) in
        let plus x : float = +.x in
        let minus x : float = -.x in
        (* In percent of the size of the picture *)
        let move dx dy =
          let dx =
            if dx > 0.
            then min (React.S.value ~%right) dx
            else max (-.React.S.value ~%left) dx
          in
          let dy =
            if dy > 0.
            then min (React.S.value ~%bottom) dy
            else max (-.React.S.value ~%top) dy
          in
          (* Not [update_left]...: they are limited by the other side, which also
             moves *)
          ~%set_sides
            ~top:(React.S.value ~%top +. dy)
            ~right:(React.S.value ~%right -. dx)
            ~bottom:(React.S.value ~%bottom -. dy)
            ~left:(React.S.value ~%left +. dx)
        in
        let move_listener cx cy =
          let width, height = picture_size ~%image in
          move (percent (cx -. !x) width) (percent (cy -. !y) height);
          x := cx;
          y := cy;
          Js.bool true
        in
        (* With a ratio: how much the height changes, in percent, when the width
           changes by one percent *)
        let height_per_width ratio =
          let width, height = picture_size ~%image in
          percent (ratio *. width /. 100.) height
        in
        (* With a ratio: the part of the change that goes to each side (top,
           right, bottom, left) *)
        let shares = function
          | `T -> 1., 0.5, 0., 0.5
          | `TR -> 1., 1., 0., 0.
          | `R -> 0.5, 1., 0.5, 0.
          | `BR -> 0., 1., 1., 0.
          | `B -> 0., 0.5, 1., 0.5
          | `BL -> 0., 0., 1., 1.
          | `L -> 0.5, 0., 0.5, 1.
          | `TL -> 1., 0., 0., 1.
        in
        let mk_listener_ratio ?x_axis ?y_axis ~dir ~ratio () cx cy =
          let cx = match x_axis with None -> !x | _ -> cx in
          let cy = match y_axis with None -> !y | _ -> cy in
          let width, _ = picture_size ~%image in
          let dx =
            percent
              (match x_axis with Some f -> f (cx -. !x) | None -> cx -. !x)
              width
          in
          let dy =
            percent
              (match y_axis with Some f -> f (cy -. !y) | None -> cy -. !y)
              (ratio *. width)
          in
          let t, r, b, l = shares dir in
          let k = height_per_width ratio in
          resize
            (t *. k, r, b *. k, l)
            (if abs_float dx > abs_float dy then dx else dy);
          x := cx;
          y := cy;
          Js.bool true
        in
        let mk_listener ?move_x ?move_y () cx cy =
          let cx, move_x =
            match move_x with Some f -> cx, f | None -> !x, fun _ -> ()
          in
          let cy, move_y =
            match move_y with Some f -> cy, f | None -> !y, fun _ -> ()
          in
          let width, height = picture_size ~%image in
          let dx = percent (cx -. !x) width in
          let dy = percent (cy -. !y) height in
          if dx <> 0.
          then (
            move_x dx;
            x := cx
          );
          if dy <> 0.
          then (
            move_y dy;
            y := cy
          );
          Js.bool true
        in
        (* With the keyboard, an edge moves by [delta] percent, positive to enlarge
           the area *)
        let move_edge dir delta =
          let sides =
            match ~%ratio with
            | None -> one_side dir
            | Some ratio -> (
                let t, r, b, l = shares dir in
                let k = height_per_width ratio in
                match dir with
                | `T | `B -> t, r /. k, b, l /. k
                | `R | `L -> t *. k, r, b *. k, l
              )
          in
          resize sides delta
        in
        let bind_keys elt f =
          Lib.bind_keys (To_dom.of_element elt) (fun ev key ->
              let step = if Js.to_bool ev##.shiftKey then 10. else 1. in
              if React.S.value ~%has_picture then f ~step key else None
          )
        in
        (* If the browser cannot display the file, nothing is cropped. The area is
           hidden until [reset], because its edges would be over the next
           elements of the page.
           With an empty source, the picture is removed, or the application
           displays it in another way: Safari then sends this event each time the
           element is put in the page, maybe after [reset]. *)
        let has_source () =
          Js.Opt.case
            (~%image##getAttribute (Js.string "src"))
            (fun () -> false)
            (fun src -> src##.length > 0)
        in
        ignore
          ( Dom_html.addEventListener ~%image Dom_html.Event.error
              (Dom_html.handler (fun _ ->
                   ~%set_has_picture false;
                   if has_source ()
                   then (
                     ~%set_sides ~top:0. ~right:0. ~bottom:0. ~left:0.;
                     crop##.style##.visibility := Js.string "hidden"
                   );
                   Js._true
               )
              )
              Js._false
            : Dom_html.event_listener_id
          );
        bind_keys ~%crop (fun ~step key ->
            let open Dom_html.Keyboard_code in
            match key with
            | ArrowRight -> Some (fun () -> move step 0.)
            | ArrowLeft -> Some (fun () -> move (-.step) 0.)
            | ArrowDown -> Some (fun () -> move 0. step)
            | ArrowUp -> Some (fun () -> move 0. (-.step))
            | _ -> None
        );
        List.iter
          (fun (edge, dir) ->
            (* [delta] is positive to the right and up, as the value *)
            let move delta =
              let enlarged =
                match dir with `T | `R -> delta | `B | `L -> -.delta
              in
              Some (fun () -> move_edge dir enlarged)
            in
            bind_keys edge (fun ~step key ->
                let open Dom_html.Keyboard_code in
                match key with
                | ArrowRight | ArrowUp -> move step
                | ArrowLeft | ArrowDown -> move (-.step)
                | PageUp -> move 10.
                | PageDown -> move (-10.)
                | End -> move 100.
                | Home -> move (-100.)
                | _ -> None
            )
          )
          [~%t_c, `T; ~%r_c, `R; ~%b_c, `B; ~%l_c, `L];
        let bind_handler add_trigger event rm_trigger get_x get_y (dom, handler)
            =
          Lwt.async (fun () ->
              add_trigger (To_dom.of_element dom) (fun ev _ ->
                  Dom.preventDefault ev;
                  Dom_html.stopPropagation ev;
                  let () = x := get_x ev in
                  let () = y := get_y ev in
                  let x =
                    Dom_html.addEventListener Dom_html.document event
                      (Dom_html.handler (fun ev -> handler (get_x ev) (get_y ev))
                      )
                      (Js.bool false)
                  in
                  let* _ =
                    Lwt.pick
                    @@ List.map (fun e -> e Dom_html.document) rm_trigger
                  in
                  Dom_html.removeEventListener x;
                  Lwt.return_unit
              )
          )
        in
        let listeners =
          match ~%ratio with
          | Some ratio ->
              [ move_listener
              ; mk_listener_ratio ~dir:`T ~y_axis:minus ~ratio ()
              ; mk_listener_ratio ~dir:`TR ~x_axis:plus ~y_axis:minus ~ratio ()
              ; mk_listener_ratio ~dir:`R ~x_axis:plus ~ratio ()
              ; mk_listener_ratio ~dir:`BR ~x_axis:plus ~y_axis:plus ~ratio ()
              ; mk_listener_ratio ~dir:`B ~y_axis:plus ~ratio ()
              ; mk_listener_ratio ~dir:`BL ~x_axis:minus ~y_axis:plus ~ratio ()
              ; mk_listener_ratio ~dir:`L ~x_axis:minus ~ratio ()
              ; mk_listener_ratio ~dir:`TL ~x_axis:minus ~y_axis:minus ~ratio ()
              ]
          | None ->
              [ move_listener
              ; mk_listener ~move_y:update_top ()
              ; mk_listener ~move_x:update_right ~move_y:update_top ()
              ; mk_listener ~move_x:update_right ()
              ; mk_listener ~move_x:update_right ~move_y:update_bottom ()
              ; mk_listener ~move_y:update_bottom ()
              ; mk_listener ~move_x:update_left ~move_y:update_bottom ()
              ; mk_listener ~move_x:update_left ()
              ; mk_listener ~move_x:update_left ~move_y:update_top ()
              ]
        in
        List.iter2
          (fun x y ->
            bind_handler mousedowns Dom_html.Event.mousemove
              [Lwt_js_events.mouseup]
              (fun ev -> Js.to_float ev##.clientX)
              (fun ev -> Js.to_float ev##.clientY)
              (x, y)
          )
          [ ~%middle
          ; ~%crop
          ; ~%t_c
          ; ~%tr_c
          ; ~%r_c
          ; ~%br_c
          ; ~%b_c
          ; ~%bl_c
          ; ~%l_c
          ; ~%tl_c
          ]
          (move_listener :: listeners);
        List.iter2
          (fun x y ->
            List.iter
              (fun x ->
                bind_handler touchstarts Dom_html.Event.touchmove
                  [Lwt_js_events.touchend; Lwt_js_events.touchcancel]
                  (fun ev ->
                    Js.Optdef.case
                      (ev##.touches##item 0)
                      (fun () -> assert false)
                      (fun x -> Js.to_float x##.clientX)
                  )
                  (fun ev ->
                    Js.Optdef.case
                      (ev##.touches##item 0)
                      (fun () -> assert false)
                      (fun x -> Js.to_float x##.clientY)
                  )
                  (x, y)
              )
              x
          )
          [ [~%crop; ~%middle]
          ; [~%t_f; ~%t_c]
          ; [~%tr_f; ~%tr_c]
          ; [~%r_f; ~%r_c]
          ; [~%br_f; ~%br_c]
          ; [~%b_f; ~%b_c]
          ; [~%bl_f; ~%bl_c]
          ; [~%l_f; ~%l_c]
          ; [~%tl_f; ~%tl_c]
          ]
          listeners
        : unit
      )]
  in
  let reset =
    [%client
      ( fun () ->
          let width, height = picture_size ~%image in
          let w, h =
            match ~%ratio with
            | Some ratio ->
                if ratio *. width <= height
                then width, ratio *. width
                else height /. ratio, height
            | None -> width, height
          in
          (* In the middle of the picture *)
          let x = percent ((width -. w) /. 2.) width
          and y = percent ((height -. h) /. 2.) height in
          ~%set_has_picture true;
          (To_dom.of_element ~%crop)##.style##.visibility := Js.string "";
          ~%set_sides ~top:y ~right:x ~bottom:y ~left:x
        : unit -> unit
      )]
  in
  ( reset
  , Eliom.Shared.React.S.l4
      [%shared fun x y w h -> x, y, w, h]
      top right bottom left
  , div
      ~a:[a_class ["ot-pup-crop-container"]]
      [t_f; tr_f; r_f; br_f; b_f; bl_f; l_f; tl_f; crop] )

let%shared input ?(a = []) content =
  let content = (content :> Html_types.label_content_fun elt list) in
  let input =
    D.Raw.input
      ~a:[a_class ["ot-pup-input"]; a_input_type `File; a_accept ["image/*"]]
      ()
  in
  input, label ~a:(a_class ["ot-pup-input-label"] :: a) (input :: content)

let%shared preview ?(a = []) () =
  D.img
    ~a:(a_class ["ot-pup-preview"] :: a)
    ~src:(Xml.uri_of_string "") ~alt:"" ()

let%shared submit ?(a = []) content =
  D.Raw.button ~a:(a_class ["ot-pup-submit"] :: a) content

(* FIXME: To be put in Lwt_js_events *)
let%client loads ?cancel_handler ?use_capture t =
  Lwt_js_events.(seq_loop load ?cancel_handler ?use_capture t)

let%client bind_input input preview ?container ?reset () =
  let onerror () =
    Option.iter
      (fun container -> container##.classList##add (Js.string "ot-no-file"))
      container;
    preview##.src := Js.string "";
    Lwt.return_unit
  in
  Option.iter
    (fun f ->
      Lwt.async (fun () -> loads preview (fun _ _ -> Lwt.return @@ f ()))
    )
    reset;
  Lwt.async (fun () ->
      Lwt_js_events.changes input (fun _ _ ->
          Js.Opt.case
            (Js.Opt.bind input##.files (fun files -> files##item 0))
            onerror
            (fun file ->
              let () =
                file_reader (Js.Unsafe.coerce file) (fun data ->
                    preview##.src := data;
                    Option.iter
                      (fun container ->
                        container##.classList##remove (Js.string "ot-no-file")
                      )
                      container
                )
              in
              Lwt.return_unit
            )
      )
  )

[%%shared
type cropping = (float * float * float * float) React.S.t

type 'a upload =
     ?progress:(int -> int -> unit)
  -> ?cropping:cropping
  -> File.file Js.t
  -> 'a Lwt.t]

let%client ocaml_service_upload ~service ~arg ?progress ?cropping file =
  Eliom.Client.call_ocaml_service ~service () ?upload_progress:progress
    (arg, (Option.map React.S.value cropping, file))

let%client do_submit input ?progress ?cropping ~upload () =
  process_file input @@ fun file ->
  let* () = upload ?progress ?cropping file in
  Lwt.return_unit

let%client bind_submit
    (input : Dom_html.inputElement Js.t Eliom.Client_value.t)
    button
    ?cropping
    ~upload
    ~after_submit
    () =
  Lwt.async (fun () ->
      Lwt_js_events.clicks button (fun ev _ ->
          Dom.preventDefault ev;
          Dom_html.stopPropagation ev;
          let* () = do_submit input ?cropping ~upload () in
          after_submit ()
      )
  )

let%client bind
    ?container ~input ~preview ?crop ~submit ~upload ~after_submit () =
  let reset, cropping =
    match crop with Some (x, y) -> Some x, Some y | _ -> None, None
  in
  let () = bind_input input preview ?container ?reset () in
  let () = bind_submit input submit ?cropping ~upload ~after_submit () in
  ()

let%server mk_service name arg_deriver =
  Eliom.Service.create_ocaml ~name ~path:Eliom.Service.No_path
    ~meth:
      (Eliom.Service.Post
         ( Eliom.Parameter.unit
         , let open Eliom.Parameter in
           ocaml "service_arg" arg_deriver
           ** ocaml "cropping" [%json: (float * float * float * float) option]
           ** file "f"
         )
      )
    ()

let%shared mk_form
    ?(after_submit = fun () -> Lwt.return_unit)
    ?crop
    ?crop_names
    ?input:(input_a, input_content = [], [])
    ?submit:(submit_a, submit_content = [], [])
    (upload : unit upload) =
  let preview = preview () in
  let input, input_label = input ~a:input_a input_content in
  let submit = submit ~a:submit_a submit_content in
  let crop, cropper_dom =
    match crop with
    | Some ratio ->
        let reset, cropping, cropper_dom =
          cropper ?ratio ?names:crop_names
            ~image:[%client To_dom.of_element ~%preview]
            ()
        in
        Some (reset, cropping), [cropper_dom]
    | None -> None, []
  in
  let form =
    D.form
      ~a:[a_class ["ot-pup-form"; "ot-no-file"]]
      [ input_label
      ; div ~a:[a_class ["ot-pup-container"]] (preview :: cropper_dom)
      ; submit
      ]
  in
  let _ =
    [%client
      ( bind ~container:(To_dom.of_form ~%form) ~input:(To_dom.of_input ~%input)
          ~preview:(To_dom.of_img ~%preview) ?crop:~%crop
          ~submit:(To_dom.of_button ~%submit)
          ~upload:~%upload ~after_submit:~%after_submit ()
        : unit
      )]
  in
  Lwt.return form
