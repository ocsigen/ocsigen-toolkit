(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2015
 * Jerome Vouillon and Vasilis Papavasileiou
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

type dow = [`Sun | `Mon | `Tue | `Wed | `Thu | `Fri | `Sat]
type intl = {i_days : string list; i_months : string list; i_start : dow}

type button_labels =
  { b_prev_year : string
  ; b_prev_month : string
  ; b_next_month : string
  ; b_next_year : string
  }

type names =
  { n_prev_year : string
  ; n_prev_month : string
  ; n_next_month : string
  ; n_next_year : string
  ; n_month : string
  ; n_year : string
  }

(* Year, month and day *)
let split_date d =
  CalendarLib.Date.(year d, int_of_month (month d), day_of_month d)

let%server today = CalendarLib.Date.today

[%%client.start]

open Lwt.Syntax
open Js_of_ocaml
open Js_of_ocaml_lwt

(* In the time zone of the browser. CalendarLib uses UTC by default. *)
let today () =
  let now = new%js Js.date_now in
  CalendarLib.Date.make now##getFullYear (now##getMonth + 1) now##getDate

let default_intl =
  { i_days = ["S"; "M"; "T"; "W"; "T"; "F"; "S"]
  ; i_months =
      [ "Jan"
      ; "Feb"
      ; "Mar"
      ; "Apr"
      ; "May"
      ; "Jun"
      ; "Jul"
      ; "Aug"
      ; "Sep"
      ; "Oct"
      ; "Nov"
      ; "Dec"
      ]
  ; i_start = `Sun
  }

type period = {begin_p : CalendarLib.Date.t; end_p : CalendarLib.Date.t}

let default_period =
  { begin_p = CalendarLib.Date.lmake ~year:1 ()
  ; end_p = CalendarLib.Date.lmake ~year:3200 ~month:12 ~day:31 ()
  }

let default_button_labels =
  { b_prev_year = "<<"
  ; b_prev_month = "<"
  ; b_next_month = ">"
  ; b_next_year = ">>"
  }

let default_names =
  { n_prev_year = "Previous year"
  ; n_prev_month = "Previous month"
  ; n_next_month = "Next month"
  ; n_next_year = "Next year"
  ; n_month = "Month"
  ; n_year = "Year"
  }

let int_of_dow = function
  | `Sun -> 0
  | `Mon -> 1
  | `Tue -> 2
  | `Wed -> 3
  | `Thu -> 4
  | `Fri -> 5
  | `Sat -> 6

let rec rotate_list ?(acc = []) l i =
  if i <= 0
  then List.append l (List.rev acc)
  else
    match l with
    | h :: l -> rotate_list ~acc:(h :: acc) l (i - 1)
    | [] -> failwith "rotate_list"

let get_rotated_days {i_days; i_start; _} =
  if List.length i_days != 7
  then invalid_arg "intl.i_days"
  else rotate_list i_days (int_of_dow i_start)

let get_months {i_months; _} =
  if List.length i_months != 12 then invalid_arg "intl.i_months" else i_months

let name_of_calendarlib_month intl m =
  List.nth (get_months intl) (CalendarLib.Date.int_of_month m - 1)

let in_period {begin_p; end_p} d = begin_p <= d && d <= end_p

(* A month is represented by its first day *)
let first_day d =
  let y, m, _ = split_date d in
  CalendarLib.Date.make y m 1

(* CalendarLib.Date.add fails on the days that do not exist (October 5th to
   14th, 1582), and days_in_month counts them *)
let add_days date n = CalendarLib.Date.(from_jd (to_jd date + n))

let month_length first =
  CalendarLib.Date.(to_jd (next first `Month) - to_jd first)

(* The month of the period that is the closest to [month] *)
let clamp_month {begin_p; end_p} month =
  max (first_day begin_p) (min (first_day end_p) month)

let prev unit period month =
  let target = clamp_month period (CalendarLib.Date.prev month unit) in
  if target < month then Some target else None

let next unit period month =
  let target = clamp_month period (CalendarLib.Date.next month unit) in
  if target > month then Some target else None

(* The column of a day: 0 for the first day of the week *)
let column {i_start; _} d =
  CalendarLib.Date.(int_of_day (day_of_week d) - int_of_dow i_start + 7) mod 7

let set_aria elt name value =
  (To_dom.of_element elt)##setAttribute
    (Js.string ("aria-" ^ name))
    (Js.string value)

(* The second result is a signal to keep: it disables the button when [target]
   gives no month. The attribute disabled would remove the focus. *)
let build_arrow classes ~target ~month ~set_month a label =
  let button =
    D.button
      ~a:
        (D.a_class classes :: D.a_button_type `Button
        :: D.a_onclick (fun _ ->
            Option.iter set_month (target (React.S.value month))
        )
        :: a
        )
      [D.txt label]
  in
  let update month =
    set_aria button "disabled" (string_of_bool (Option.is_none (target month)))
  in
  button, React.S.map update month

(* The first and the last years of the list. Without a period, only the years
   around the current one and the displayed one, for the list not to be too long:
   the other years can be reached in several steps. *)
let year_range period displayed =
  match period with
  | Some {begin_p; end_p} ->
      ( min displayed (CalendarLib.Date.year begin_p)
      , max displayed (CalendarLib.Date.year end_p) )
  | None ->
      let current = CalendarLib.Date.year (today ()) in
      ( max
          (CalendarLib.Date.year default_period.begin_p)
          (min displayed current - 100)
      , min
          (CalendarLib.Date.year default_period.end_p)
          (max displayed current + 20) )

let build_select cl name options =
  D.select ~a:[D.a_class ["ot-c-select-" ^ cl]; D.a_aria "label" [name]] options

(* Displays the month given by the signal. The second result are signals to
   keep: they update the lists and the buttons. *)
let build_header ~labels ~names ~intl ~period:period_opt ~month ~set_month =
  let period = Option.value period_opt ~default:default_period in
  let months = List.map (fun m -> D.option (D.txt m)) (get_months intl) in
  let select_year = build_select "year" names.n_year []
  and select_month = build_select "month" names.n_month months in
  let year_list = To_dom.of_select select_year
  and month_list = To_dom.of_select select_month in
  let on_change _ _ =
    let year = int_of_string (Js.to_string year_list##.value)
    and month = month_list##.selectedIndex + 1 in
    set_month (clamp_month period (CalendarLib.Date.make year month 1));
    Lwt.return_unit
  in
  Lwt.async (fun () -> Lwt_js_events.changes year_list on_change);
  Lwt.async (fun () -> Lwt_js_events.changes month_list on_change);
  let update_year year =
    let first, last = year_range period_opt year in
    Manip.replaceChildren select_year
      (List.init
         (last - first + 1)
         (fun i -> D.option (D.txt (string_of_int (first + i))))
      );
    year_list##.selectedIndex := year - first;
    List.iteri
      (fun i option ->
        let month = CalendarLib.Date.make year (i + 1) 1 in
        (To_dom.of_option option)##.disabled
        := Js.bool (clamp_month period month <> month)
      )
      months
  and update_month month =
    let _, m, _ = split_date month in
    month_list##.selectedIndex := m - 1
  in
  (* The default labels are symbols: they need a name for screen readers, and
     the style sheet replaces them by icons *)
  let arrow cl target label name =
    let classes, a, label =
      match labels with
      | Some labels -> [], [], label labels
      | None ->
          ["ot-c-icon"], [D.a_aria "label" [name]], label default_button_labels
    in
    build_arrow
      (Printf.sprintf "ot-c-%s-button" cl :: classes)
      ~target:(target period) ~month ~set_month a label
  in
  let prev_year, update_prev_year =
    arrow "prev-year" (prev `Year) (fun l -> l.b_prev_year) names.n_prev_year
  and prev_month, update_prev_month =
    arrow "prev" (prev `Month) (fun l -> l.b_prev_month) names.n_prev_month
  and next_month, update_next_month =
    arrow "next" (next `Month) (fun l -> l.b_next_month) names.n_next_month
  and next_year, update_next_year =
    arrow "next-year" (next `Year) (fun l -> l.b_next_year) names.n_next_year
  in
  ( D.th
      ~a:[D.a_colspan 7; D.a_class ["ot-c-header"]]
      [ D.div
          ~a:[D.a_class ["ot-c-bar"]]
          [ D.div ~a:[D.a_class ["ot-c-pv-button"]] [prev_year; prev_month]
          ; D.div ~a:[D.a_class ["ot-c-select"]] [select_month; select_year]
          ; D.div ~a:[D.a_class ["ot-c-nx-button"]] [next_month; next_year]
          ]
      ]
  , [ React.S.map update_year (React.S.map CalendarLib.Date.year month)
    ; React.S.map update_month month
    ; update_prev_year
    ; update_prev_month
    ; update_next_month
    ; update_next_year
    ] )

type day =
  { date : CalendarLib.Date.t
  ; cell : Html_types.td elt
  ; number : Html_types.div elt
  }

(* With [~interactive:true], the days are buttons. They are disabled until
   [make_clickable] is called. *)
let build_days ~interactive ~period ~intl first =
  let today = today () in
  let year, month, _ = split_date first in
  let month = List.nth (get_months intl) (month - 1) in
  let build_day i =
    let date = add_days first i in
    let day = CalendarLib.Date.day_of_month date in
    let c =
      if not (in_period period date)
      then "ot-c-out-period"
      else if date < today
      then "ot-c-past"
      else if date = today
      then "ot-c-today"
      else "ot-c-future"
    in
    let button =
      if interactive && in_period period date
      then
        [ D.a_role ["button"]
        ; D.a_tabindex (-1)
        ; D.a_aria "label" [Printf.sprintf "%d %s %d" day month year]
        ; D.a_aria "disabled" ["true"]
        ]
      else []
    and current = if date = today then [D.a_aria "current" ["date"]] else [] in
    let number = D.div ~a:(button @ current) [D.txt (string_of_int day)] in
    {date; cell = D.td ~a:[D.a_class [c]] [number]; number}
  in
  List.init (month_length first) build_day

(* The same day in another month, or the last one of this month *)
let add_months date n =
  let _, _, d = split_date date in
  let first = CalendarLib.Date.(add (first_day date) (Period.month n)) in
  add_days first (min d (month_length first) - 1)

let is_right_to_left elt =
  let style = Dom_html.window##getComputedStyle (To_dom.of_element elt) in
  Js.to_string style##.direction = "rtl"

(* The day that gets the focus after a key *)
let day_of_key ~intl ~right_to_left ev date =
  let add_days n = Some (add_days date n)
  and next = if right_to_left then -1 else 1
  and months = if Js.to_bool ev##.shiftKey then 12 else 1 in
  let open Dom_html.Keyboard_code in
  match of_event ev with
  | ArrowLeft -> add_days (-next)
  | ArrowRight -> add_days next
  | ArrowUp -> add_days (-7)
  | ArrowDown -> add_days 7
  | Home -> add_days (-column intl date)
  | End -> add_days (6 - column intl date)
  | PageUp -> Some (add_months date (-months))
  | PageDown -> Some (add_months date months)
  | _ -> None

(* Always six rows, for the height to be the same for all the months *)
let build_rows ~intl month days =
  let first = column intl month in
  let cell i =
    match if i < first then None else List.nth_opt days (i - first) with
    | Some {cell; _} -> cell
    | None -> D.td []
  in
  List.init 6 (fun i -> D.tr (List.init 7 (fun j -> cell ((7 * i) + j))))

let make :
       ?init:int * int * int
    -> ?highlight:(int -> int -> int list Lwt.t)
    -> ?click_non_highlighted:bool
    -> ?update:(int * int * int) React.E.t
    -> ?action:(int -> int -> int -> unit Lwt.t)
    -> ?period:
         CalendarLib.Date.field CalendarLib.Date.date
         * CalendarLib.Date.field CalendarLib.Date.date
    -> ?button_labels:button_labels
    -> ?names:names
    -> ?intl:intl
    -> unit
    -> [> `Div] elt =
 fun ?init ?highlight ?(click_non_highlighted = false) ?update ?action ?period
     ?button_labels ?(names = default_names) ?(intl = default_intl) () ->
  let period_opt =
    Option.map (fun (begin_p, end_p) -> {begin_p; end_p}) period
  in
  let period = Option.value period_opt ~default:default_period in
  let init =
    match init with
    | Some (y, m, d) -> CalendarLib.Date.make y m d
    | None -> today ()
  in
  CalendarLib.Printer.month_name := name_of_calendarlib_month intl;
  let chosen, set_chosen = React.S.create init in
  let month, set_month = React.S.create (first_day init) in
  let set_month m = set_month m in
  (* The last day used, chosen or not *)
  let cursor, set_cursor = React.S.create init in
  let interactive = click_non_highlighted || Option.is_some highlight in
  let choose y m d =
    let date = CalendarLib.Date.make y m d in
    set_chosen date;
    set_cursor date;
    match action with Some action -> action y m d | None -> Lwt.return_unit
  in
  let make_clickable {date; cell; number} =
    if in_period period date
    then (
      let y, m, d = split_date date in
      Manip.Class.add cell "ot-c-clickable";
      set_aria number "disabled" "false";
      Lwt.async (fun () ->
          Lwt_js_events.clicks (To_dom.of_td cell) (fun _ _ -> choose y m d)
      )
    )
  in
  let show_highlight highlight month days =
    let y, m, _ = split_date month in
    let* highlighted = highlight y m in
    List.iter
      (fun ({date; cell; _} as day) ->
        if List.mem (CalendarLib.Date.day_of_month date) highlighted
        then (
          Manip.Class.add cell "ot-c-highlight";
          if not click_non_highlighted then make_clickable day
        )
      )
      days;
    Lwt.return_unit
  in
  let body = D.tbody [] in
  let show_month month =
    let days = build_days ~interactive ~period ~intl month in
    Manip.replaceChildren body (build_rows ~intl month days);
    if click_non_highlighted then List.iter make_clickable days;
    Option.iter
      (fun highlight ->
        Lwt.async (fun () -> show_highlight highlight month days)
      )
      highlight;
    days
  in
  let show_chosen days chosen =
    List.iter
      (fun {date; cell; number} ->
        let is_chosen = date = chosen in
        if is_chosen
        then Manip.Class.add cell "ot-c-current"
        else Manip.Class.remove cell "ot-c-current";
        if interactive && in_period period date
        then set_aria number "pressed" (string_of_bool is_chosen)
      )
      days
  in
  (* Tab only goes to one day, and the other keys to the other ones *)
  let show_cursor days cursor =
    let days = List.filter (fun {date; _} -> in_period period date) days in
    let is_displayed date = List.exists (fun day -> day.date = date) days in
    let default = List.map (fun {date; _} -> date) days in
    let stop = List.find_opt is_displayed (cursor :: today () :: default) in
    List.iter
      (fun {date; number; _} ->
        (To_dom.of_div number)##.tabIndex := if Some date = stop then 0 else -1
      )
      days
  in
  let header, update_header =
    build_header ~labels:button_labels ~names ~intl ~period:period_opt ~month
      ~set_month
  in
  let days = React.S.map ~eq:( == ) show_month month in
  let move_to date =
    let date = max period.begin_p (min period.end_p date) in
    set_month (first_day date);
    set_cursor date;
    List.iter
      (fun day -> if day.date = date then (To_dom.of_div day.number)##focus)
      (React.S.value days)
  in
  let on_key ev _ =
    let is_target {number; _} =
      Js.Opt.case ev##.target
        (fun () -> false)
        (fun target -> Js.strict_equals target (To_dom.of_element number))
    in
    let handle f = Dom.preventDefault ev; f () in
    ( match List.find_opt is_target (React.S.value days) with
    | Some {date; cell; _}
      when not
             (Js.to_bool ev##.altKey
             || Js.to_bool ev##.ctrlKey
             || Js.to_bool ev##.metaKey
             ) -> (
        let open Dom_html.Keyboard_code in
        match of_event ev with
        | Enter | NumpadEnter | Space ->
            handle (fun () -> (To_dom.of_td cell)##click)
        | _ ->
            Option.iter
              (fun date -> handle (fun () -> move_to date))
              (day_of_key ~intl ~right_to_left:(is_right_to_left body) ev date)
      )
    | _ -> ()
    );
    Lwt.return_unit
  in
  if interactive
  then
    Lwt.async (fun () -> Lwt_js_events.keydowns (To_dom.of_element body) on_key);
  let thead =
    D.thead
      [ D.tr [header]
      ; D.tr (List.map (fun d -> D.th [D.txt d]) (get_rotated_days intl))
      ]
  in
  let elt = D.div [D.tablex ~a:[D.a_class ["ot-c-table"]] ~thead [body]] in
  let follow (y, m, d) =
    set_month (CalendarLib.Date.make y m 1);
    Lwt.async (fun () -> choose y m d)
  in
  Eliom.Lib.Dom_reference.retain (To_dom.of_element elt)
    ~keep:
      ( update_header
      , React.S.l2 show_chosen days chosen
      , ( if interactive
          then React.S.l2 show_cursor days cursor
          else React.S.const ()
        )
      , Option.map (React.E.map follow) update
      );
  elt

let%server make :
       ?init:int * int * int
    -> ?highlight:(int -> int -> int list Lwt.t) Eliom.Client_value.t
    -> ?click_non_highlighted:bool
    -> ?update:(int * int * int) React.E.t Eliom.Client_value.t
    -> ?action:(int -> int -> int -> unit Lwt.t) Eliom.Client_value.t
    -> ?period:
         CalendarLib.Date.field CalendarLib.Date.date
         * CalendarLib.Date.field CalendarLib.Date.date
    -> ?button_labels:button_labels
    -> ?names:names
    -> ?intl:intl
    -> unit
    -> [> `Div] elt =
 fun ?init ?highlight ?click_non_highlighted ?update ?action ?period
     ?button_labels ?names ?intl () ->
  ( C.node
      [%client
        ( make ?init:~%init ?highlight:~%highlight
            ?click_non_highlighted:~%click_non_highlighted ?update:~%update
            ?action:~%action ?period:~%period ?intl:~%intl
            ?button_labels:~%button_labels ?names:~%names ()
          : [> `Div] elt
        )]
    : [`Div] elt
    :> [> `Div] elt
  )

let%shared make_date_picker ?init ?update ?button_labels ?names ?intl ?period ()
    =
  let init =
    match init with Some init -> init | None -> split_date (today ())
  in
  let v, f = Eliom.Shared.React.S.create init in
  let action =
    [%client
      fun y m d ->
        ~%f (y, m, d);
        Lwt.return_unit]
  and click_non_highlighted = true in
  let d =
    make ~init ~click_non_highlighted ?update ?button_labels ?names ?intl
      ?period ~action ()
  in
  d, v
