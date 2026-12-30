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

[%%shared.start]

(** {2 Calendar widget}

    {!make_date_picker} returns a calendar and the date that the user chooses, a
    React signal: the rest of the page can follow it.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#calendar" title="Live demo of Ot.Calendar" width=375 height=425 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#calendar}Open the demo in its own page}

    {@ocaml file=calendar.ml[
    open Eliom.Content.Html

    let string_of_date (year, month, day) =
      Printf.sprintf "%04d-%02d-%02d" year month day

    let demo () =
      let calendar, date = Ot.Calendar.make_date_picker () in
      [ calendar
      ; F.p [F.txt "You chose "; R.txt (React.S.map string_of_date date); F.txt "."]
      ]
    ]}

    {!make} has more options: highlight some days, or call a function after each
    click. With [make], only the highlighted days are clickable, unless you give
    [~click_non_highlighted:true]. Both functions can allow only the dates of a
    period. [~intl] translates the names of the days and of the months, and
    [~names] the names of the arrows and of the lists, for screen readers.

    The style of the calendar is in [ot_datetime.css], with the time picker and
    the toggle. The calendar takes the width of its container, from 280 to 320
    pixels. Its colors are CSS variables, to set on [.ot-c-table], for example
    [--ot-c-accent]: the style sheet lists them, with the classes of the
    elements. *)

type intl =
  { i_days : string list
  ; i_months : string list
  ; i_start : [`Sun | `Mon | `Tue | `Wed | `Thu | `Fri | `Sat]
  }
(** [intl] is the type of internationalization specifiers. [i_days]
    contains the names of the weekdays, starting with
    Sunday. [i_months] contains the names of the months, starting with
    January. [i_start] specifies the first day of the week. *)

type button_labels =
  { b_prev_year : string
  ; b_prev_month : string
  ; b_next_month : string
  ; b_next_year : string
  }
(** An instance of [button_labels] is used to customize the button
    labels. The defaults are "<<", "<", ">", and ">>". *)

val make :
     ?init:int * int * int
  -> ?highlight:(int -> int -> int list Lwt.t) Eliom.Client_value.t
  -> ?click_non_highlighted:bool
  -> ?update:(int * int * int) React.E.t Eliom.Client_value.t
  -> ?action:(int -> int -> int -> unit Lwt.t) Eliom.Client_value.t
  -> ?period:
       CalendarLib.Date.field CalendarLib.Date.date
       * CalendarLib.Date.field CalendarLib.Date.date
  -> ?button_labels:button_labels
  -> ?intl:intl
  -> unit
  -> [> `Div] Eliom.Content.Html.elt
(** [make ?highlight ?click_any ?action] produces a calendar.

    If a client-side function [highlight] is provided, [highlight y m]
    needs to produce the list of days for the month [m] of the year
    [y] that need to be visually denoted.

    If [click_non_highlighted] is [true], every date is clickable;
    otherwise, only the dates that [highlight] returns (if [highlight]
    is provided) are clickable.

    If a client-side function [action] is provided, when the user
    clicks on the date [d]:[m]:[y], [action y m d] is called. 
    
    If [period] is provided, the calendar will have a period restriction
    between the two dates given contained in [update].
    *)

val make_date_picker :
     ?init:int * int * int
  -> ?update:(int * int * int) React.E.t Eliom.Client_value.t
  -> ?button_labels:button_labels
  -> ?intl:intl
  -> ?period:
       CalendarLib.Date.field CalendarLib.Date.date
       * CalendarLib.Date.field CalendarLib.Date.date
  -> unit
  -> [> `Div] Eliom.Content.Html.elt * (int * int * int) Eliom.Shared.React.S.t
(** [make_date_picker ?init ()] returns a client-side reactive signal
    [(y, m, d)] corresponding to the date [d]:[m]:[y] that the user
    clicks on. The optional parameter [init] provides an initial value
    for the signal.
    [?intl] is used to internationalize the calendar (see {!intl}). The default
    behavior is for English.
*)
