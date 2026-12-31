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
(*
   TODO:
 - Circular carousel (swipe to first page after last page): only for the wheel
   for now
 - Wheel: do not take face_size as parameter but compute it
   (what if generated server side?)

 - number of visible elements: fix computation
   (for example if we have 1 fully visible and 2 * 2/3 elements,
    the current version will return 2)
   and add first/last (partially)
   visible elements.
*)

open%client Js_of_ocaml

[%%client open Js_of_ocaml_lwt]
[%%shared open Eliom.Content.Html]
[%%shared open Eliom.Content.Html.F]
[%%shared open Lwt.Syntax]

let%shared default_make_transform ~vertical ?(delta = 0) pos =
  let p = -pos * 100 in
  if vertical
  then Printf.sprintf "translateY(%d%%) translateY(%dpx)" p delta
  else Printf.sprintf "translateX(%d%%) translateX(%dpx)" p delta
(* then Printf.sprintf "translate3d(0, %.3f%%, 0)" d *)
(* else Printf.sprintf "translate3d(%.3f%%, 0, 0)" d *)

(* translate3d possibly more efficient on some devices ... *)
(* But causing troubles ...
   For example some content cannot have border-radius on Chrome ... *)

let%client ot_swiping = "ot-swiping"

type%shared 'a t =
  { elt : 'a Eliom.Content.Html.elt
  ; pos : int Eliom.Shared.React.S.t
  ; pos_post : int Eliom.Shared.React.S.t
  ; vis_elts : int Eliom.Shared.React.S.t
  ; swipe_pos : float React.S.t Eliom.Client_value.t
  }

(* The places of the pages, computed from the sizes measured by the browser *)
type%client layout =
  { last : int (* the last position *)
  ; start : int -> float
        (* the distance in pixels between the first page and this one *)
  ; rest : int -> float
        (* the distance in pixels between the first position and this one *)
  ; moved : int -> float -> float
        (* [moved pos offset] is the number of pages between [pos] and a place at
           [offset] pixels from it. It is positive after [pos], for a negative
           offset. *)
  ; visible : int -> int
        (* the number of fully visible pages at this position, at least 1 *)
  }

let%client size_along ~vertical elt =
  if vertical then elt##.offsetHeight else elt##.offsetWidth

(* All the pages have the size of [container] *)
let%client equal_layout ~vertical ~nb_pages carousel container =
  let size = size_along ~vertical container in
  let visible =
    if size = 0
    then 1
    else
      (* +1 below is to avoid rounding error observed on Chrome for MacOS: *)
      (* We consider that 1 element is visible when less than 1 is visible
         (for example if we want margins between elements) *)
      max 1 (truncate (float (size_along ~vertical carousel + 1) /. float size))
  in
  { last = max 0 (nb_pages - visible)
  ; start = (fun page -> float (page * size))
  ; rest = (fun pos -> float (pos * size))
  ; moved = (fun _ offset -> -.offset /. float size)
  ; visible = (fun _ -> visible)
  }

(* The beginning and the end of each page, from the beginning of the first one.
   The browser gives no place to a page that is not displayed: it is at the end
   of the previous one. *)
let%client page_bounds ~vertical pages =
  let start page = if vertical then page##.offsetTop else page##.offsetLeft in
  let _, bounds =
    List.fold_left
      (fun (origin, bounds) page ->
        let size = size_along ~vertical page in
        let previous_end = match bounds with [] -> 0 | (_, e) :: _ -> e in
        match origin with
        | _ when size = 0 -> origin, (previous_end, previous_end) :: bounds
        | None -> Some (start page), (0, size) :: bounds
        | Some origin' ->
            let start = start page - origin' in
            origin, (start, start + size) :: bounds
      )
      (None, []) pages
  in
  Array.of_list (List.rev bounds)

(* Each page has its own size. The first one is at the beginning of [container],
   and the last one at its end. The sizes are rounded by the browser, hence the
   tolerance of 1 pixel. *)
let%client variable_layout ~vertical container pages =
  let bounds = page_bounds ~vertical pages in
  let starts = Array.map fst bounds and ends = Array.map snd bounds in
  let nb_pages = Array.length bounds in
  let size = size_along ~vertical container in
  let max_rest =
    if nb_pages = 0
    then 0
    else if size = 0
    then (* The carousel is not displayed: all positions are possible *) max_int
    else max 0 (ends.(nb_pages - 1) - size)
  in
  (* The initial position given by the program can be wrong *)
  let existing pos = max 0 (min pos (nb_pages - 1)) in
  let rest pos =
    if nb_pages = 0 then 0 else min starts.(existing pos) max_rest
  in
  let rec find_last pos =
    if pos >= nb_pages - 1 || starts.(pos) >= max_rest - 1
    then pos
    else find_last (pos + 1)
  in
  let last = find_last 0 in
  let ratio distance length =
    if length <= 0 then 0. else distance /. float length
  in
  (* The place at [distance] pixels from the first position, as a number of
     pages. It is linear between two positions. If several positions are at the
     same place, because of pages of size 0, [current] is preferred. *)
  let position_at ~current distance =
    let rec find pos =
      let next = float (rest (pos + 1)) in
      if pos < last && (next < distance || (next = distance && pos < current))
      then find (pos + 1)
      else pos
    in
    let pos = find 0 in
    let length =
      if pos < last
      then rest (pos + 1) - rest pos
      else if nb_pages = 0
      then 0
      else ends.(pos) - starts.(pos)
    in
    float pos +. ratio (distance -. float (rest pos)) length
  in
  let visible pos =
    let pos = existing pos in
    let limit = rest pos + size + 1 in
    let rec count n =
      if pos + n < nb_pages && ends.(pos + n) <= limit then count (n + 1) else n
    in
    if size = 0 then 1 else max 1 (count 0)
  in
  { last
  ; start = (fun page -> float starts.(page))
  ; rest = (fun pos -> float (rest pos))
  ; moved =
      (fun pos offset ->
        position_at ~current:pos (float (rest pos) -. offset) -. float pos
      )
  ; visible
  }

(* What the program can read *)
type%client state =
  { current : int
  ; reached_page : int (* the current page at the end of the last move *)
  ; visible_pages : int
  ; swiped : float
  }

type%server signals

(* One signal for each field of [state] *)
type%client signals =
  { current_s : int React.S.t
  ; reached_page_s : int React.S.t
  ; visible_pages_s : int React.S.t
  ; swiped_s : float React.S.t
  }

(* The signal of a field, with its initial value: it is the same on both sides,
   no need to set it again. *)
let%shared shared_signal
    (initial : int)
    (signals : signals Eliom.Client_value.t)
    (field : (signals -> int React.S.t) Eliom.Client_value.t) =
  let default =
    [%client
      ( Some (~%field ~%signals, fun ?step:_ _ -> ())
        : (int React.S.t * (?step:React.step -> int -> unit)) option
      )]
  in
  fst (Eliom.Shared.React.S.create ~default ~reset_default:true initial)

type%client page =
  { node : Dom_html.element Js.t
  ; slide : float -> unit (* see [Dynamic_children.sliding] *)
  ; mutable scroll : int (* its scroll position, with [full_height] *)
  }

let%client page_node {node; _} = node

(* Class "ot-active" is on all the visible pages, and only on them. Same thing
   for their bullets and their titles in the ribbon. *)
let%client set_active nodes pos size =
  let class_ = Js.string "ot-active" in
  List.iteri
    (fun i node ->
      if i >= pos && i < pos + size
      then node##.classList##add class_
      else node##.classList##remove class_
    )
    nodes

type%client motion =
  | Still
  | Swiped (* it follows a finger *)
  | Going_to of int (* it goes by itself to this place *)

(* See [make]. If [loop] is true, the first page comes after the last one:
   [make_transform] must show each page again every [n] positions, where [n] is
   the number of pages, and all the pages must have the same size. [onmove]
   gets the position on the screen when the carousel enters the page, then in
   each frame while it moves and once after that. [contents] is present if the
   list of pages can change: [l] is its initial value on this side. *)
let%shared make_gen
    ~loop
    ?(onmove : (float -> unit) Eliom.Client_value.t option)
    ?(a = [])
    ?(vertical = false)
    ?(position = 0)
    ?(transition_duration = 0.6)
    ?(inertia = 1.0)
    ?(swipeable = true)
    ?(allow_overswipe = false)
    ?(update :
       [`Goto of int | `Next | `Prev] React.event Eliom.Client_value.t option
       )
    ?(disabled = Eliom.Shared.React.S.const false)
    ?(full_height = `No)
    ?(page_size : [`Equal | `Variable] = `Equal)
    ?make_transform
    ?(make_page_attribute = [%shared fun ~vertical:_ _ -> []])
    ?(contents : Dynamic_children.contents Eliom.Client_value.t option)
    l =
  let a = (a :> Html_types.div_attrib attrib list) in
  let position = if loop then position else max 0 position in
  let make_transform =
    match make_transform, page_size with
    | None, _ -> [%shared default_make_transform]
    | Some f, `Equal -> f
    | Some _, `Variable ->
        invalid_arg
          "Ot.Carousel.make: make_transform with pages of variable size"
  in
  (* We wrap all pages in a div in order to add class carpage,
     for efficiency reasons in CSS (avoids selector ".ot-car2>*")*)
  let pages =
    List.mapi
      (fun i e ->
        let clss =
          if i >= position && i < position + 1
          then ["ot-carpage"; "ot-active"]
          else if page_size = `Variable && i < position
          then
            (* The place of the initial page is not known before the browser
               measures the pages. Without the previous ones, it is the first
               one. *)
            ["ot-carpage"; "ot-car-before"]
          else ["ot-carpage"]
        in
        D.div
          ~a:
            (a_class clss
            :: Eliom.Shared.Value.local make_page_attribute ~vertical i
            )
          [e]
      )
      l
  in
  let initial_translation =
    if position = 0 || page_size = `Variable
    then []
    else
      [ a_style
          ("transform: "
          ^ (Eliom.Shared.Value.local make_transform) ~vertical position
          )
      ]
  in
  let d2 = D.div ~a:(a_class ["ot-car2"] :: initial_translation) pages in
  let d =
    D.div
      ~a:
        (a_class
           ("ot-carousel"
            :: (if vertical then "ot-vertical" else "ot-horizontal")
            :: (if full_height = `No then [] else ["ot-full-height"])
           @ match page_size with `Equal -> [] | `Variable -> ["ot-variable"]
           )
        :: a
        )
      [d2]
  in
  let signals =
    [%client
      ( let vertical = ~%vertical in
        let d2' = To_dom.of_element ~%d2 in
        let d = To_dom.of_element ~%d in
        let loop = ~%loop in
        let make_page node =
          { node
          ; slide =
              Dynamic_children.sliding node
                ~axis:(if vertical then `Y else `X)
                ~duration:~%transition_duration
          ; scroll = 0
          }
        in
        let new_page content =
          Dom_html.createDiv Dom_html.document
          |> Dynamic_children.fill ~class_:"ot-carpage" content
          |> make_page
        in
        (* The pages in the carousel. Without [contents], they do not change. *)
        let pages =
          ref (List.map (fun p -> make_page (To_dom.of_element p)) ~%pages)
        in
        let replace_pages new_pages =
          let previous = List.map page_node !pages in
          pages := new_pages;
          Dynamic_children.replace d2' ~previous (List.map page_node new_pages)
        in
        ( match ~%contents with
        | Some {Dynamic_children.initial = Some contents; _} ->
            replace_pages (List.map new_page contents)
        | Some {Dynamic_children.initial = None; _} | None -> ()
        );
        let nb_pages () = List.length !pages in
        let page_size = ~%page_size in
        let measure () =
          match page_size with
          | `Equal -> equal_layout ~vertical ~nb_pages:(nb_pages ()) d d2'
          | `Variable ->
              variable_layout ~vertical d2' (List.map page_node !pages)
        in
        let layout = ref (measure ()) in
        (* The place of the current page. Without [loop], place [i] is page [i].
           With [loop], there is a place for each integer, and page [i] is at
           places [i], [i + nb_pages], [i - nb_pages]... *)
        let place = ref ~%position in
        (* The place at the end of the last move *)
        let reached = ref !place in
        let page_at place =
          if loop
          then
            let nb_pages = nb_pages () in
            ((place mod nb_pages) + nb_pages) mod nb_pages
          else place
        in
        let valid_place place =
          if loop then place else max 0 (min place !layout.last)
        in
        (* The place of [page] that is the nearest to the current one *)
        let nearest_place page =
          if loop
          then
            let forward = page_at (page - !place) in
            if 2 * forward > nb_pages ()
            then !place + forward - nb_pages ()
            else !place + forward
          else page
        in
        let transform ?offset place =
          match page_size with
          | `Equal ->
              let delta =
                Option.map (fun x -> Float.(to_int (round x))) offset
              in
              ~%make_transform ~vertical ?delta place
          | `Variable ->
              Swipe.translate
                (if vertical then `Y else `X)
                (Option.value offset ~default:0. -. !layout.rest place)
        in
        let mobile =
          Swipe.create d2' ~transform:(fun offset -> transform ~offset !place)
        in
        let motion = ref Still in
        (**********************
       state
       *)
        let initial_state =
          { current = !place
          ; reached_page = !place
          ; visible_pages = 1
          ; swiped = 0.
          }
        in
        (* The last state that the program was told *)
        let published = ref initial_state in
        let current_changes, set_current = React.E.create () in
        let reached_changes, set_reached = React.E.create () in
        let visible_changes, set_visible = React.E.create () in
        let swiped_changes, set_swiped = React.E.create () in
        let current_state () =
          { current = page_at !place
          ; reached_page = page_at !reached
          ; visible_pages = !layout.visible !place
          ; swiped =
              ( match !motion with
              | Swiped -> !layout.moved !place (Swipe.offset mobile)
              | Still | Going_to _ -> 0.
              )
          }
        in
        let show_active {current; visible_pages; _} =
          set_active (List.map page_node !pages) current visible_pages
        in
        (* The pages can come from [contents] *)
        show_active initial_state;
        (* Tells the program and the style sheet what changed. The signals that
           do not change are not in the React step: the program can create
           elements that depend on them. *)
        let publish () =
          let state = current_state () and previous = !published in
          published := state;
          if
            state.current <> previous.current
            || state.visible_pages <> previous.visible_pages
          then show_active state;
          let step = React.Step.create () in
          if state.current <> previous.current
          then set_current ~step state.current;
          if state.visible_pages <> previous.visible_pages
          then set_visible ~step state.visible_pages;
          if state.swiped <> previous.swiped then set_swiped ~step state.swiped;
          React.Step.execute step;
          if state.reached_page <> previous.reached_page
          then set_reached state.reached_page
        in
        (********************** end *)
        (**********************
       full_height
       *)
        (* The margin added during a move *)
        let margin = ref None in
        let set_margin delta page =
          (page_node page)##.style##.marginTop
          := Js.string (string_of_int (delta - page.scroll) ^ "px")
        in
        let set_top_margin () =
          if not (vertical || Option.is_some !margin)
          then
            let dist =
              match ~%full_height with
              (* In full height mode, just before swiping,
             we add margin on top of columns,
             to adapt it to the current scroll position of page.
             *)
              | `No -> None
              | `No_header -> Some 0
              | `Header (f : unit -> int) -> Some (f ())
            in
            Option.iter
              (fun dist ->
                let delta = max 0 (dist - int_of_float (Size.client_top d)) in
                margin := Some delta;
                let pos = page_at !place in
                List.iteri
                  (fun i page ->
                    if i <> pos
                    then set_margin delta page
                    else
                      (* we save the scroll position of active column: *)
                      page.scroll <- delta
                  )
                  !pages
              )
              dist
        in
        let unset_top_margin () =
          (* In full height mode, after swiping,
         we remove the margins and set the correct
         scroll position for the page *)
          let dist =
            match ~%full_height, vertical with
            (* In full height mode, during swipe,
           we add margin on top of columns,
           to adapt it to the current scroll position of page.
           *)
            | _, true -> None
            | `No, _ -> None
            | `No_header, _ -> Some 0
            | `Header (f : unit -> int), _ -> Some (f ())
          in
          Option.iter
            (fun dist ->
              margin := None;
              let delta = -max 0 (dist - int_of_float (Size.client_top d)) in
              let pos = page_at !place in
              List.iteri
                (fun i page ->
                  (page_node page)##.style##.marginTop := Js.string "0px";
                  if i = pos
                  then
                    (Js.Unsafe.coerce Dom_html.window)##scrollBy
                      0 (page.scroll + delta)
                )
                !pages
            )
            dist
        in
        (********************** end *)
        (* The position on the screen, also during a move. The size is 0 if the
           carousel is not displayed. *)
        let displayed_position () =
          match Swipe.offset mobile with
          | 0. -> float !place
          | offset -> float !place +. !layout.moved !place offset
        in
        (* Whether [follow_move] will be called in the next frame *)
        let following = ref false in
        let rec follow_move onmove =
          onmove (displayed_position ());
          following := !motion <> Still;
          if !following
          then
            ignore
              (Dom_html.window##requestAnimationFrame
                 (Js.wrap_callback (fun _ -> follow_move onmove))
              )
        in
        let report_position () =
          if not !following then Option.iter follow_move ~%onmove
        in
        let set_place new_place =
          place := new_place;
          d2'##.style##.transform := Js.string (transform new_place)
        in
        (* The current page does not move on the screen, even if the size of the
           previous ones changed *)
        let relayout () =
          match page_size with
          | `Equal -> layout := measure ()
          | `Variable when size_along ~vertical d2' = 0 ->
              (* Not displayed: the last known layout is still the right one *)
              ()
          | `Variable ->
              Swipe.update mobile (fun () ->
                  layout := measure ();
                  set_place !place
              )
        in
        (* To call before all moves, by the program or by a finger *)
        let start_move new_motion =
          motion := new_motion;
          Manip.Class.add ~%d2 ot_swiping;
          set_top_margin ();
          (* After the margins: a scroll bar can appear *)
          relayout ();
          report_position ()
        in
        (* The last place asked by the user or the program. It is not always a
           valid one, for example if the images of the pages are not loaded
           yet. *)
        let wanted = ref ~%position in
        let displayed () = size_along ~vertical d2' > 0 in
        (* To call when the size of the pages or of the carousel changed *)
        let settle () =
          let can_move =
            match page_size with
            | `Variable -> true
            | `Equal ->
                (* The number of visible pages is not known if the carousel is
                   not displayed *)
                Option.is_some ~%contents && displayed ()
          in
          if can_move && !motion = Still && valid_place !wanted <> !place
          then (
            Swipe.update mobile (fun () -> set_place (valid_place !wanted));
            reached := !place
          );
          publish ()
        in
        let go_to ?velocity new_place =
          start_move (Going_to new_place);
          wanted :=
            if loop then new_place else max 0 (min new_place (nb_pages () - 1));
          let new_place = valid_place new_place in
          motion := Going_to new_place;
          Swipe.move ~duration:~%transition_duration ?velocity
            ~by:(!layout.rest !place -. !layout.rest new_place)
            ~onend:(fun () ->
              motion := Still;
              unset_top_margin ();
              Manip.Class.remove ~%d2 ot_swiping;
              reached := !place;
              settle ()
            )
            mobile
            (fun () -> set_place new_place; publish ())
        in
        (* Tells the changes of size to the program *)
        let observer =
          new%js ResizeObserver.resizeObserver
            (Js.wrap_callback (fun _ _ -> relayout (); settle ()))
        in
        let observed = ref false in
        let observe_pages pages =
          if !observed && page_size = `Variable
          then List.iter (fun page -> observer##observe (page_node page)) pages
        in
        (* Puts [new_pages] in the carousel. The current page does not move on
           the screen, or the one that replaces it takes its place. The other
           ones slide to their new place. This is called during a React step:
           the signals must not be set here, it returns the new state. *)
        let change_pages new_pages =
          relayout ();
          let previous = !pages in
          let previous_layout = !layout and previous_place = !place in
          Swipe.update mobile (fun () ->
              replace_pages new_pages;
              layout := measure ();
              let follow place =
                valid_place (Dynamic_children.follow ~previous new_pages place)
              in
              reached := follow !reached;
              set_place (follow !place)
          );
          wanted := !place;
          ( match !motion with
          | Going_to _ -> motion := Going_to !place
          | Still | Swiped -> ()
          );
          (* Before measuring or scrolling: in full height mode, only the active
             page has its height *)
          let state = current_state () in
          published := state;
          show_active state;
          let is_kept page = List.memq page new_pages in
          let is_new page = not (List.memq page previous) in
          List.iter
            (fun page ->
              if not (is_kept page) then observer##unobserve (page_node page)
            )
            previous;
          observe_pages (List.filter is_new new_pages);
          Option.iter
            (fun delta ->
              List.iter (set_margin delta) (List.filter is_new new_pages)
            )
            !margin;
          if displayed ()
          then (
            let offset = Swipe.offset mobile in
            let size = float (size_along ~vertical d) in
            let near distance = abs_float (distance +. offset) < 2. *. size in
            List.iteri
              (fun i page ->
                Option.iter
                  (fun previous_i ->
                    let distance = !layout.start i -. !layout.rest !place in
                    let previous_distance =
                      previous_layout.start previous_i
                      -. previous_layout.rest previous_place
                    in
                    if
                      distance <> previous_distance
                      && (near distance || near previous_distance)
                    then page.slide (distance -. previous_distance)
                  )
                  (Dynamic_children.index_of page previous)
              )
              new_pages;
            let current = List.nth_opt new_pages !place in
            let previous_current = List.nth_opt previous previous_place in
            let same_current =
              match current, previous_current with
              | Some page, Some previous -> page == previous
              | None, _ | _, None -> false
            in
            if !motion = Still && not same_current then unset_top_margin ()
          );
          state
        in
        let list_changes =
          match ~%contents with
          | None -> React.E.never
          | Some contents ->
              Dynamic_children.changes ~node_of:page_node ~make:new_page !pages
                contents
              |> React.E.map change_pages
        in
        (* When the list changes, all the signals change in the same step *)
        let signal field changes =
          React.E.select [React.E.map field list_changes; changes]
          |> React.S.hold (field initial_state)
        in
        let signals =
          { current_s = signal (fun s -> s.current) current_changes
          ; reached_page_s = signal (fun s -> s.reached_page) reached_changes
          ; visible_pages_s = signal (fun s -> s.visible_pages) visible_changes
          ; swiped_s = signal (fun s -> s.swiped) swiped_changes
          }
        in
        (* Even if the program does not use the signals *)
        Eliom.Lib.Dom_reference.retain d ~keep:signals;
        let publish_later = Lib.after_react_step publish in
        ( match page_size with
        | `Equal ->
            (*VVV I recompute the size everytime we touch the carousel
            and when the window is resized (?).
            Should be: every time the carousel size or content size changes
            and/or: provide a function to recompute size *)
            Eliom.Lib.Dom_reference.retain d
              ~keep:
                (React.S.map
                   (fun _ -> relayout (); publish ())
                   (if vertical then Size.height else Size.width)
                )
        | `Variable -> ()
        );
        Lwt.async (fun () ->
            let* () = Nodeready.nodeready d2' in
            List.iter
              (fun page ->
                (page_node page)##.classList##remove (Js.string "ot-car-before")
              )
              !pages;
            relayout ();
            set_place (valid_place !wanted);
            reached := !place;
            report_position ();
            publish ();
            if page_size = `Variable || Option.is_some ~%contents
            then (
              observed := true;
              observer##observe d;
              observer##observe d2';
              observe_pages !pages;
              Eliom.Lib.Dom_reference.retain d ~keep:observer
            );
            Lwt.return_unit
        );
        if ~%swipeable
        then
          Swipe.gesture
            ~axis:(if vertical then `Y else `X)
            ~enabled:(fun () -> not (React.S.value ~%disabled))
            ~range:(fun () ->
              if loop || ~%allow_overswipe
              then neg_infinity, infinity
              else (
                ( match page_size with
                | `Equal ->
                    (* The size can change without a resize of the window. This
                       function can be called during a React step. *)
                    relayout (); publish_later ()
                | `Variable ->
                    (* The observer does it. [relayout] calls [Swipe.update],
                       which calls this function. *)
                    ()
                );
                let {rest; last; _} = !layout in
                let first_offset = rest !place in
                min 0. (first_offset -. rest last), first_offset
              )
            )
            ~onstart:(fun () -> start_move Swiped; publish ())
            ~onmove:(fun _ -> publish ())
            ~onend:(fun ~velocity offset ->
              let inertia =
                velocity *. ~%transition_duration *. ~%inertia /. 2.
              in
              relayout ();
              let pages =
                Float.round (!layout.moved !place (offset +. inertia))
              in
              let new_place = valid_place (!place + int_of_float pages) in
              (* Several positions can be at the same place, because of pages of
                 size 0 *)
              let same_place = !layout.rest new_place = !layout.rest !place in
              go_to ~velocity (if same_place then !place else new_place)
            )
            ~oncancel:(fun _ -> go_to !place)
            d mobile;
        ignore
          (Option.map
             (fun update ->
               Eliom.Lib.Dom_reference.retain d
                 ~keep:
                   (React.E.map
                      (Lib.after_react_step (fun (v, previous) ->
                           match v with
                           | `Goto page ->
                               (* The list can change between the event and this
                                  call *)
                               let page =
                                 if previous == !pages
                                 then page
                                 else
                                   Dynamic_children.follow ~previous !pages page
                               in
                               let new_place = nearest_place page in
                               (* The event can come from the change of
                                  [pos], for example if another carousel follows
                                  this one: do not restart the move, nor forget
                                  the place wanted. It is not possible to
                                  distinguish it from a request of the user. *)
                               let already_there =
                                 match !motion, page_size with
                                 | Going_to target, _ ->
                                     target = valid_place new_place
                                 | Still, `Variable -> new_place = !place
                                 | Still, `Equal | Swiped, _ -> false
                               in
                               if not already_there then go_to new_place
                           | `Next ->
                               if loop || !place < !layout.last
                               then go_to (!place + 1)
                           | `Prev ->
                               if loop || !place > 0 then go_to (!place - 1)
                       )
                      )
                      (React.E.filter
                         (fun _ -> not (React.S.value ~%disabled))
                         update
                      |> React.E.map (fun v -> v, !pages)
                      )
                   )
             )
             ~%update
          );
        signals
        : signals
      )]
  in
  { elt = d
  ; pos = shared_signal position signals [%client fun s -> s.current_s]
  ; pos_post =
      shared_signal position signals [%client fun s -> s.reached_page_s]
  ; vis_elts = shared_signal 1 signals [%client fun s -> s.visible_pages_s]
  ; swipe_pos = [%client (~%signals.swiped_s : float React.S.t)]
  }

let%shared make
    ?a
    ?vertical
    ?position
    ?transition_duration
    ?inertia
    ?swipeable
    ?allow_overswipe
    ?update
    ?disabled
    ?full_height
    ?page_size
    ?make_transform
    ?make_page_attribute
    l =
  make_gen ~loop:false ?a ?vertical ?position ?transition_duration ?inertia
    ?swipeable ?allow_overswipe ?update ?disabled ?full_height ?page_size
    ?make_transform ?make_page_attribute l

let%shared spinner () = D.div ~a:[a_class ["ot-icon-animation-spinning"]] []

let%shared default_fail_fun e =
  if Eliom.Config.get_debugmode ()
  then em [txt (Printexc.to_string e)]
  else
    let e = Printexc.to_string e in
    ignore
      [%client
        ( Console.console##error
            (Js.string ("Carousel content failed with " ^ ~%e))
          : unit
        )];
    em ~a:[a_class ["ot-icon-error"]] []

let%shared default_fail_ref :
    (exn -> Html_types.div_content Eliom.Content.Html.elt) ref =
  ref default_fail_fun

let%shared default_fail e =
  ( !default_fail_ref e
    : Html_types.div_content Eliom.Content.Html.elt
    :> [< Html_types.div_content] Eliom.Content.Html.elt
  )

let%client set_default_fail f =
  default_fail_ref :=
    ( f
      : exn -> [< Html_types.div_content] Eliom.Content.Html.elt
      :> exn -> Html_types.div_content Eliom.Content.Html.elt
    )

let%shared generate_content generator =
  Lwt.catch
    (fun () -> Eliom.Shared.Value.local generator ())
    (fun e -> Lwt.return (default_fail e))

(* on the client side we generate the contents of the initially visible page
   asynchronously so the tabs will be rendered right away *)
let%client generate_initial_contents ~spinner sleeper gen =
  let s = spinner () in
  ( Lwt.async @@ fun () ->
    let* contents = generate_content gen in
    (* wait until DOM elements are created before attempting to replace them *)
    let* parent = sleeper in
    ignore @@ To_dom.of_element parent;
    Manip.replaceSelf s contents;
    Lwt.return ()
  );
  Lwt.return (s, ref @@ None)

(* on the server side we generate all the visible contents right away *)
let%server generate_initial_contents ~spinner:_ _ gen =
  let* contents = generate_content gen in
  Lwt.return (contents, ref @@ None)

let%shared make_lazy
    ?a
    ?vertical
    ?(position = 0)
    ?transition_duration
    ?inertia
    ?swipeable
    ?allow_overswipe
    ?update
    ?disabled
    ?full_height
    ?page_size
    ?make_transform
    ?make_page_attribute
    ?(spinner = spinner)
    gen_contents =
  let gen_contents =
    ( gen_contents
      :> (unit -> Html_types.div_content elt Lwt.t) Eliom.Shared.Value.t list
    )
  in
  let sleeper, wakener = Lwt.wait () in
  let mk_contents : int -> 'gen -> ('a elt * ('a elt * 'gen) option ref) Lwt.t =
   fun i gen ->
    if i = position
    then generate_initial_contents ~spinner sleeper gen
    else
      Lwt.return
      @@
      let s = spinner () in
      s, ref @@ Some (s, gen)
  in
  let* contents, spinners_and_generators =
    Lwt.map List.split
    @@ Lwt_list.map_s (fun x -> x)
    @@ List.mapi mk_contents gen_contents
  in
  let carousel =
    make ?a ?vertical ~position ?transition_duration ?inertia ?swipeable
      ?allow_overswipe ?update ?disabled ?full_height ?page_size ?make_transform
      ?make_page_attribute contents
  in
  Lwt.wakeup wakener carousel.elt;
  (* Pages of variable size are often partly visible: at most one before the
     fully visible ones, and one after. *)
  let partly_visible =
    match page_size with Some `Variable -> 1 | Some `Equal | None -> 0
  in
  (* generate initial content (client-side) *)
  (* replace spinners with content when switched to for the first time *)
  let _ =
    [%client
      ( if ~%spinners_and_generators = []
        then ()
        else
          Eliom.Lib.Dom_reference.retain
            (To_dom.of_element ~%(carousel.elt))
            ~keep:
              (React.S.l2
                 (fun pos visible ->
                   List.iteri
                     (fun i spinner_and_generator ->
                       match !spinner_and_generator with
                       | Some (spinner, gen_content)
                         when i >= pos - ~%partly_visible
                              && i < pos + visible + ~%partly_visible ->
                           spinner_and_generator := None;
                           Lwt.async (fun () ->
                               let* content = generate_content gen_content in
                               Manip.replaceSelf spinner content;
                               Lwt.return_unit
                           )
                       | _ -> ()
                     )
                     ~%spinners_and_generators
                 )
                 ~%carousel.pos ~%carousel.vis_elts
              )
        : unit
      )]
  in
  Lwt.return carousel

let%shared bullet_class i pos size =
  Eliom.Shared.React.S.l2
    [%shared
      fun p size -> if ~%i >= p && ~%i < p + size then ["ot-active"] else []]
    pos size

let%shared bullets
    ?(a = [])
    ?attributes
    ~(change : ([> `Goto of int | `Next | `Prev] -> unit) Eliom.Client_value.t)
    ~pos
    ~length
    ?(size = Eliom.Shared.React.S.const 1)
    ?content
    () =
  let a = (a :> Html_types.ul_attrib attrib list) in
  let bullet i c =
    let class_ = bullet_class i pos size in
    let a =
      match attributes with
      | None -> []
      | Some l -> (List.nth l i :> Html_types.li_attrib attrib list)
    in
    li
      ~a:
        (a_class ["ot-bullet-nav-item"]
        :: R.a_class class_
        :: a_onclick [%client fun _ -> ~%change (`Goto ~%i)]
        :: a
        )
      c
  in
  let content =
    match content with
    | Some content when List.length content = length -> content
    | None ->
        let rec empty l res =
          if l = 0 then res else empty (l - 1) ([] :: res)
        in
        empty length []
    | _ -> invalid_arg "content"
  in
  ul ~a:(a_class ["ot-bullet-nav"] :: a) (List.mapi bullet content)

(* An item of a list that can change, with one item for each page. Its index is
   not always [i]: [follow_pages] does the rest in the client program. *)
let%shared item ~class_ ~pos ~size i content =
  let value s = Eliom.Shared.Value.local (Eliom.Shared.React.S.value s) in
  let is_active = i >= value pos && i < value pos + value size in
  D.li
    ~a:[a_class (if is_active then [class_; "ot-active"] else [class_])]
    content

(* The items of [list] when [contents] changes. [items] are the initial ones. A
   click on an item goes to its page. *)
let%client follow_pages ~class_ ~change ~pos ~size ~contents list items =
  let make content =
    Dom_html.createLi Dom_html.document |> Dynamic_children.fill ~class_ content
  in
  let current = ref items in
  let show items =
    Dynamic_children.replace list ~previous:!current items;
    current := items
  in
  Option.iter
    (fun contents -> show (List.map make contents))
    contents.Dynamic_children.initial;
  let items =
    Dynamic_children.changes ~node_of:Fun.id ~make !current contents
    |> React.E.map (fun items -> show items; items)
    |> React.S.hold ~eq:( == ) !current
  in
  Eliom.Lib.Dom_reference.retain list
    ~keep:(React.S.l3 set_active items pos size);
  let on_click ev =
    let is_clicked item =
      Js.Opt.case ev##.target
        (fun () -> false)
        (fun target -> Js.to_bool (item##contains (target :> Dom.node Js.t)))
    in
    List.iteri
      (fun i item -> if is_clicked item then change (`Goto i))
      (React.S.value items);
    Js._true
  in
  ignore
    (Dom_html.addEventListener list Dom_html.Event.click
       (Dom_html.handler on_click)
       Js._false
    );
  items

(* [contents] is present if the list of titles can change: [l] is its initial
   value on this side. *)
let%shared ribbon_gen
    ?(a = [])
    ~(change : ([> `Goto of int | `Next | `Prev] -> unit) Eliom.Client_value.t)
    ~pos
    ?(size = Eliom.Shared.React.S.const 1)
    ?(initial_gap = 0)
    ?(transition_duration = 0.6)
    ?(cursor : float React.S.t Eliom.Client_value.t option)
    ?(contents : Dynamic_children.contents Eliom.Client_value.t option)
    l =
  let a = (a :> Html_types.div_attrib attrib list) in
  let title_class = "ot-car-ribbon-list-item" in
  let title i content =
    match contents with
    | None ->
        D.li
          ~a:
            [ a_class [title_class]
            ; R.a_class (bullet_class i pos size)
            ; a_onclick [%client fun _ -> ~%change (`Goto ~%i)]
            ]
          content
    | Some _ -> item ~class_:title_class ~pos ~size i content
  in
  let l = List.mapi title l in
  let the_ul = D.ul ~a:[a_class ["ot-car-ribbon-list"]] l in
  let cursor_elt =
    Option.map (fun _ -> D.div ~a:[a_class ["ot-car-cursor"]] []) cursor
  in
  let cursor_l = match cursor_elt with None -> [] | Some c -> [c] in
  let container =
    D.div ~a:(a_class ["ot-car-ribbon"] :: a) (the_ul :: cursor_l)
  in
  ignore
    [%client
      ( let transition_duration = ~%transition_duration in
        let set_cursor_transition cursor duration =
          cursor##.style##.transitionDuration
          := Js.string (Printf.sprintf "%.2fs" duration)
        in
        let add_transition cursor =
          set_cursor_transition cursor transition_duration
        in
        let remove_transition cursor = set_cursor_transition cursor 0. in
        let the_ul = ~%the_ul in
        let the_ul' = To_dom.of_element the_ul in
        let container = ~%container in
        let container' = To_dom.of_element container in
        let initial_gap = ~%initial_gap in
        let cursor_elt' = Option.map To_dom.of_element ~%cursor_elt in
        let containerwidth, set_containerwidth =
          React.S.create container'##.offsetWidth
        in
        let curleft, set_curleft = React.S.create initial_gap in
        let set_curleft left = set_curleft Float.(to_int (round left)) in
        (* The elements of the titles: *)
        let titles =
          let initial_titles = List.map To_dom.of_element ~%l in
          match ~%contents with
          | None -> React.S.const initial_titles
          | Some contents ->
              follow_pages the_ul' initial_titles ~class_:~%title_class
                ~change:~%change ~pos:~%pos ~size:~%size ~contents
        in
        (* Moving the ribbon with fingers: *)
        let fmax () = float initial_gap in
        let fmin () =
          let ul_width = the_ul'##.scrollWidth in
          float (React.S.value containerwidth - ul_width - initial_gap)
        in
        let move_ribbon =
          Swipe.bind ~min:fmin ~max:fmax ~transition_duration
            ~compute_final_pos:(fun ~velocity left ->
              let inertia = velocity *. transition_duration /. 2. in
              max (fmin ()) (min (fmax ()) (left +. inertia))
            )
            ~onstart:(fun _ -> Option.iter remove_transition cursor_elt')
            ~onmove:set_curleft
            ~onend:(fun left ->
              Option.iter add_transition cursor_elt';
              set_curleft left
            )
            the_ul
        in
        (* No animation when the page is displayed *)
        let animated = ref false in
        Lwt.async (fun () ->
            let* () = Nodeready.nodeready container' in
            (* Ribbon position: *)
            set_containerwidth container'##.offsetWidth;
            Noderesize.noderesize (Noderesize.attach container') (fun () ->
                set_containerwidth container'##.offsetWidth
            );
            (* noderesize is not very reliable, for example if we remove the
         node from page and put it back.
         As a temporary workaround, a also update containerwidth
         when the browser window's size changes: *)
            Eliom.Lib.Dom_reference.retain container'
              ~keep:
                (Size.width
                |> React.S.map @@ fun _ ->
                   (* This delay is a hack to make the ribbon work when it is inside of a
           container that is sticky due to [Sticky.make_sticky]. The problem
           is that Sticky functions by moving around the contents of the
           container in the DOM when the window is resized. This destroys the
           noderesize but there is also a race condition with this code here
           that runs on window resizing. So we make sure the ribbon code runs
           AFTER it has been placed into the fixed container by Sticky. *)
                   Lwt.async @@ fun () ->
                   let* _ = Lwt_js.sleep 0.05 in
                   set_containerwidth container'##.offsetWidth;
                   Lwt.return_unit
                );
            (* Changing the position of the ribbon when the carousel position
         changes or when the size of the window changes: *)
            Eliom.Lib.Dom_reference.retain container'
              ~keep:
                (React.S.l4
                   (fun titles pos size containerwidth ->
                     match
                       ( Dynamic_children.nth titles pos
                       , Dynamic_children.nth titles (pos + size - 1) )
                     with
                     | Some firstselectedelt, Some lastselectedelt ->
                         let left = firstselectedelt##.offsetLeft in
                         let right =
                           lastselectedelt##.offsetLeft
                           + lastselectedelt##.offsetWidth
                         in
                         (* We try to center the active columns *)
                         let newleft = -(left + right - containerwidth) / 2 in
                         (* If there is space before but not after,
                      or vice-versa,
                      we prefer balancing the whole: *)
                         let ul_width = the_ul'##.scrollWidth in
                         let newleft =
                           if newleft > 0
                           then max initial_gap ((containerwidth - ul_width) / 2)
                           else if newleft + ul_width < containerwidth
                           then
                             min
                               (containerwidth - ul_width - initial_gap)
                               ((containerwidth - ul_width) / 2)
                           else newleft
                         in
                         let newleft = float newleft in
                         set_curleft newleft;
                         if !animated
                         then (
                           (* A swipe of the ribbon removes it *)
                           Option.iter add_transition cursor_elt';
                           move_ribbon newleft
                         )
                         else move_ribbon ~duration:0. newleft
                     | _ -> ()
                   )
                   titles ~%pos ~%size containerwidth
                );
            (* Cursor: *)
            ( match ~%cursor_elt, ~%cursor with
            | Some cursor_elt, Some cursor ->
                let moving = ref false in
                Eliom.Lib.Dom_reference.retain container'
                  ~keep:
                    (React.S.l6
                       (fun titles pos offset size curleft _ ->
                         if (not !moving) && offset <> 0.
                         then (
                           (* Carousel is being swiped.
                      Removing transition on cursor. *)
                           moving := true;
                           Option.iter remove_transition cursor_elt'
                         );
                         if offset = 0. && !moving
                         then (
                           moving := false;
                           Option.iter add_transition cursor_elt'
                         );
                         let previouselt =
                           if pos > 0
                           then Dynamic_children.nth titles (pos - 1)
                           else None
                         in
                         let nextelt =
                           Dynamic_children.nth titles (pos + size)
                         in
                         match
                           ( Dynamic_children.nth titles pos
                           , Dynamic_children.nth titles (pos + size - 1) )
                         with
                         | Some firstselectedelt, Some lastselectedelt ->
                             let offset_left =
                               if offset >= 0.
                               then
                                 offset *. float firstselectedelt##.offsetWidth
                               else
                                 match previouselt with
                                 | None -> 0.
                                 | Some elt -> offset *. float elt##.offsetWidth
                             in
                             let offset_right =
                               if offset <= 0.
                               then
                                 offset *. float lastselectedelt##.offsetWidth
                               else
                                 match nextelt with
                                 | None -> 0.
                                 | Some elt -> offset *. float elt##.offsetWidth
                             in
                             let left =
                               firstselectedelt##.offsetLeft + curleft
                             in
                             let width =
                               lastselectedelt##.offsetLeft
                               + lastselectedelt##.offsetWidth
                               - firstselectedelt##.offsetLeft
                               + Float.(
                                   to_int (round (offset_right -. offset_left))
                                 )
                             in
                             let transform =
                               Js.string
                                 (Printf.sprintf "translateX(%dpx)"
                                    (left + Float.(to_int (round offset_left)))
                                 )
                             in
                             let width =
                               Js.string (string_of_int width ^ "px")
                             in
                             let style =
                               (To_dom.of_element cursor_elt)##.style
                             in
                             style##.transform := transform;
                             (Js.Unsafe.coerce style)##.webkitTransform
                             := transform;
                             style##.width := width
                         | _ -> ()
                       )
                       titles ~%pos cursor ~%size curleft containerwidth
                    )
            | _ -> ()
            );
            Lwt.return_unit
        );
        Lwt.async (fun () ->
            let* () = Nodeready.nodeready container' in
            let* () = Lwt_js_events.request_animation_frame () in
            animated := true;
            Option.iter add_transition cursor_elt';
            Lwt.return_unit
        )
        : _
      )];
  container

let%shared blur = function true -> ["ot-blurred"] | false -> []

let%shared previous
    ?(a = [])
    ~(change : ([> `Prev | `Goto of int] -> unit) Eliom.Client_value.t)
    ?(offset = Eliom.Shared.React.S.const 1)
    ?(loop = false)
    ~pos
    content =
  let change =
    (change :> ([`Prev | `Goto of int] -> unit) Eliom.Client_value.t)
  in
  Form.button_no_value ~button_type:`Button
    ~a:
      (R.a_class
         (Eliom.Shared.React.S.map
            [%shared fun p -> blur ((not ~%loop) && p = 0)]
            pos
         )
      :: a_class ["ot-car-prev"]
      :: a_onclick
           [%client
             fun _ ->
               let offset = React.S.value ~%offset in
               ~%change
                 ( if offset > 1
                   then `Goto (React.S.value ~%pos - offset)
                   else `Prev
                 )]
      :: (a :> Html_types.button_attrib Eliom.Content.Html.attrib list)
      )
    content

let%shared ribbon
    ?a ~change ~pos ?size ?initial_gap ?transition_duration ?cursor l =
  ribbon_gen ?a ~change ~pos ?size ?initial_gap ?transition_duration ?cursor l

let%shared next_gen
    ?(a = [])
    ~(change : ([> `Next | `Goto of int] -> unit) Eliom.Client_value.t)
    ?(offset = Eliom.Shared.React.S.const 1)
    ?(loop = false)
    ~pos
    ~vis_elts
    ~length
    content =
  let change =
    (change :> ([`Next | `Goto of int] -> unit) Eliom.Client_value.t)
  in
  Form.button_no_value ~button_type:`Button
    ~a:
      (R.a_class
         (Eliom.Shared.React.S.l3
            [%shared fun p s length -> blur ((not ~%loop) && p + s >= length)]
            pos vis_elts length
         )
      :: a_class ["ot-car-next"]
      :: a_onclick
           [%client
             fun _ ->
               let offset = React.S.value ~%offset in
               ~%change
                 ( if offset > 1
                   then `Goto (React.S.value ~%pos + offset)
                   else `Next
                 )]
      :: (a :> Html_types.button_attrib Eliom.Content.Html.attrib list)
      )
    content

let%shared next ?a ~change ?offset ?loop ~pos ~vis_elts ~length content =
  let length = Eliom.Shared.React.S.const length in
  next_gen ?a ~change ?offset ?loop ~pos ~vis_elts ~length content

module%shared Reactive = struct
  module RList = Eliom.Shared.ReactiveData.RList

  (* The value on this side *)
  let value l = Eliom.Shared.Value.local (RList.value l)

  let make
      ?a
      ?vertical
      ?position
      ?transition_duration
      ?inertia
      ?swipeable
      ?allow_overswipe
      ?update
      ?disabled
      ?full_height
      ?page_size
      l =
    make_gen ~loop:false ?a ?vertical ?position ?transition_duration ?inertia
      ?swipeable ?allow_overswipe ?update ?disabled ?full_height ?page_size
      ~contents:(Dynamic_children.single_contents l)
      (value l)

  let ribbon ?a ~change ~pos ?size ?initial_gap ?transition_duration ?cursor l =
    ribbon_gen ?a ~change ~pos ?size ?initial_gap ?transition_duration ?cursor
      ~contents:(Dynamic_children.contents l)
      (value l)

  let bullets
      ?(a = [])
      ~(change : ([> `Goto of int | `Next | `Prev] -> unit) Eliom.Client_value.t)
      ~pos
      ~length
      ?(size = Eliom.Shared.React.S.const 1)
      () =
    let a = (a :> Html_types.ul_attrib attrib list) in
    let class_ = "ot-bullet-nav-item" in
    let contents =
      Eliom.Shared.React.S.map
        [%shared
          fun length : Html_types.li_content_fun elt list list ->
            List.init length (fun _ -> [])]
        length
      |> RList.from_signal
    in
    let bullets = List.mapi (item ~class_ ~pos ~size) (value contents) in
    let list = D.ul ~a:(a_class ["ot-bullet-nav"] :: a) bullets in
    let _ =
      [%client
        ( ignore
            (follow_pages (To_dom.of_element ~%list)
               (List.map To_dom.of_element ~%bullets)
               ~class_:~%class_ ~change:~%change ~pos:~%pos ~size:~%size
               ~contents:~%(Dynamic_children.contents contents)
            )
          : unit
        )]
    in
    list

  let next = next_gen
end

(* (\* Menu + prev/next buttons *\) *)
(* let nav ?(a = []) ~change ~pos ?size l = *)
(*   let menu = menu ~change ~pos ?size l in *)
(*   let prev = button *)
(*       ~button_type:`Button *)
(*       ~a:[a_class ["ot-car-prev"]; *)
(*           a_onclick {{ fun _ -> %change `Prev }}] *)
(*       [txt ([%i18n prev_col ())] *)
(*   in *)
(*   let next = button *)
(*       ~button_type:`Button *)
(*       ~a:[a_class ["ot-car-next"]; *)
(*           a_onclick {{ fun _ -> %change `Next }}] *)
(*       [txt ([%i18n next_col ())] *)
(*   in *)
(*   D.div ~a:(a_class ["ot-car-nav"]::a) [prev; menu; next] *)

let%client bind_arrow_keys ?use_capture ?(vertical = false) ~change elt =
  Lwt_js_events.keydowns ?use_capture elt (fun ev _ ->
      let change d =
        Dom_html.stopPropagation ev;
        Dom.preventDefault ev;
        change d
      in
      let on_control =
        match Dom_html.opt_tagged ev##.target with
        | Some (Dom_html.Textarea _) -> true
        | Some (Dom_html.Input _) -> true
        | Some (Dom_html.Select _) -> true
        (* In the open list of a <select> with appearance: base-select *)
        | Some (Dom_html.Option _) -> true
        | _ ->
            Js.Opt.case ev##.target
              (fun () -> false)
              (fun x ->
                Js.to_bool (x##hasAttribute (Js.string "contenteditable"))
              )
      in
      let with_modifier =
        Js.to_bool ev##.altKey
        || Js.to_bool ev##.ctrlKey
        || Js.to_bool ev##.metaKey
      in
      let key = ev##.keyCode in
      if on_control || with_modifier || Js.to_bool ev##.defaultPrevented
      then ()
      else if vertical
      then (
        if key = 40 (* down *)
        then change `Next
        else if key = 38 (* up *)
        then change `Prev
      )
      else if key = 39 (* right *)
      then change `Next
      else if key = 37 (* left *)
      then change `Prev;
      Lwt.return_unit
  )

let%shared wheel_compute_angle pos faces swipe_pos =
  (float pos +. swipe_pos) *. (360. /. float faces)

let%shared wheel_make_transform z faces face_size ~vertical ?(delta = 0) pos =
  let angle =
    wheel_compute_angle pos faces (-.float delta /. float face_size)
  in
  if vertical
  then Printf.sprintf "translateZ(%dpx) rotateX(%.3fdeg)" (-z) angle
  else Printf.sprintf "translateZ(%dpx) rotateY(%.3fdeg)" (-z) angle

let%shared wheel_page_style z faces ~vertical page_number =
  let v = if vertical then "X" else "Y" in
  let angle = -.float page_number *. 360. /. float faces in
  a_style
    (Printf.sprintf "transform: rotate%s(%.3fdeg) translateZ(%dpx)" v angle z)

(* The pages that are more than half a turn from the position on the screen are
   hidden: another one can have the same place. It changes at the back of the
   wheel, where the pages are not visible. *)
let%shared wheel_page_visibility displayed_position faces page_number =
  R.a_class
    (Eliom.Shared.React.S.map
       [%shared
         fun position ->
           let half_turn = float ~%faces /. 2. in
           let distance = float ~%page_number -. position in
           if distance <= -.half_turn || distance > half_turn
           then ["ot-hidden-wheel-face"]
           else []]
       displayed_position
    )

(* With fewer pages than this, a wheel that loops would show only the current
   one *)
let%shared wheel_min_loop = 5

(* With fewer faces, the wheel is too small to look like a cylinder *)
let%shared wheel_min_faces = 12

let%shared wheel
    ?(a = [])
    ?(vertical = true)
    ?(position = 0)
    ?transition_duration
    ?inertia
    ?allow_overswipe
    ?update
    ?disabled
    ?(loop = false)
    ?faces
    ?(face_size = 25)
    content =
  let a = a_class ["ot-wheel"] :: a in
  let nb_pages = List.length content in
  let loop = loop && nb_pages >= wheel_min_loop in
  let faces =
    match faces with
    | _ when loop -> nb_pages
    | Some faces -> faces
    | None ->
        (* At least a quarter of the turn is empty: as the wheel shows less than
           a quarter of a turn on each side of the current page, the last page
           is not seen before the first one. *)
        max wheel_min_faces (((4 * nb_pages) + 2) / 3)
  in
  (* The two ends of the list can be visible at the same time, or several pages
     have the same place *)
  let may_hide_pages =
    (not loop) && (allow_overswipe = Some true || 4 * nb_pages > 3 * faces)
  in
  let z =
    int_of_float (float face_size /. (2. *. tan (3.14159 /. float faces)))
  in
  let displayed_position, set_displayed_position =
    Eliom.Shared.React.S.create (float position)
  in
  let onmove =
    if may_hide_pages
    then
      Some
        [%client
          (fun position -> ~%set_displayed_position position : float -> unit)]
    else None
  in
  let c =
    make_gen ~loop ?onmove ~a ~vertical ~position ?transition_duration ?inertia
      ?allow_overswipe ?update ?disabled
      ~make_transform:[%shared wheel_make_transform ~%z ~%faces ~%face_size]
      ~make_page_attribute:
        [%shared
          fun ~vertical page_number ->
            let style = wheel_page_style ~%z ~%faces ~vertical page_number in
            if ~%may_hide_pages
            then
              [ wheel_page_visibility ~%displayed_position ~%faces page_number
              ; style
              ]
            else [style]]
      content
  in
  c.elt, c.pos, c.swipe_pos

(* To test, uncomment the following lines: *)

(* {client{ *)

(*    let _ = *)
(*      Lwt.async (fun () -> *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        let ev, send_ev = React.E.create () in *)
(*        let d, _ = make *)
(*            ~position:2 *)
(*            ~update:ev *)
(*            [div [h1 [txt "Coucou 1"]]; *)
(*             div [h1 [txt "Bonjour 2"]]; *)
(*             div [h1 [txt "Salut 3"]]; *)
(*             div [h1 [txt "Hello 4"]]; *)
(*            ] *)
(*        in *)
(*        Manip.appendToBody d; *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev `Next; *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev `Next; *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev `Prev; *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev `Next; *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev `Prev; *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev (`Goto 0); *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev (`Goto 3); *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev (`Goto 1); *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev (`Goto 0); *)
(*        lwt () = Lwt_js.sleep 1. in *)
(*        send_ev (`Goto 3); *)
(*        Lwt.return_unit *)
(*      ) *)

(*  }} *)
