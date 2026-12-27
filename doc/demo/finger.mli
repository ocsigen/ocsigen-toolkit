(** The mouse as a finger, to try on a computer the widgets that need a touch
    screen. For the demos only: most widgets ignore the mouse. *)

val of_mouse :
     (unit -> Html_types.div_content_fun Eliom.Content.Html.elt list)
  -> unit
  -> [> `Div] Eliom.Content.Html.elt list
(** [of_mouse demo] is [demo], where a move with the button of the mouse pressed
    is also a move of a finger. *)
