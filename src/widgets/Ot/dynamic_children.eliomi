(** The children of an element of the page that follow a reactive list. This is
    for the widgets that need to know which child comes from which element of
    the list, such as {!Carousel}. In the other cases, use
    [Eliom.Content.Html.R]. *)

(**/**)

[%%client.start]

open Js_of_ocaml

(** {2 Changes of the list} *)

[%%server.start]

type contents

[%%client.start]

type contents =
  { initial : Dom.node Js.t list list option
        (** The initial contents, or [None] if the widget was created with
            them. It is not the case if the server created the widget with other
            ones, because the list is not the same on both sides. *)
  ; changes : Dom.node Js.t list ReactiveData.RList.msg React.E.t
  }
(** A reactive list of contents. Each content is a list of nodes. *)

[%%shared.start]

val contents :
     'a Eliom.Content.Html.elt list Eliom.Shared.ReactiveData.RList.t
  -> contents Eliom.Client_value.t

val single_contents :
     'a Eliom.Content.Html.elt Eliom.Shared.ReactiveData.RList.t
  -> contents Eliom.Client_value.t
(** Each content has only one element. *)

[%%client.start]

val changes :
     node_of:('a -> Dom_html.element Js.t)
  -> make:(Dom.node Js.t list -> 'a)
  -> 'a list
  -> contents
  -> 'a list React.E.t
(** [changes ~node_of ~make children contents] occurs when the list of contents
    changes, with the new list of children. [children] is the initial one,
    [node_of] gives the element of the page of a child, and [make] creates the
    child of a new content. If a content is already in a child, it stays there.
*)

val replace :
     #Dom_html.element Js.t
  -> previous:Dom_html.element Js.t list
  -> Dom_html.element Js.t list
  -> unit
(** [replace container ~previous children] replaces the children [previous] of
    [container]. Moving an element resets a part of its state, such as its
    scroll position: the ones that keep their place are not touched. *)

val fill :
     class_:string
  -> Dom.node Js.t list
  -> #Dom_html.element Js.t
  -> Dom_html.element Js.t
(** Gives a class and a content to a new element. *)

(** {2 Places in a list} *)

val index_of : 'a -> 'a list -> int option
(** The comparison is physical, as in [List.memq]. *)

val nth : 'a list -> int -> 'a option
(** [None] if there is no element at this index, also if it is negative. *)

val follow : previous:'a list -> 'a list -> int -> int
(** [follow ~previous l i] is the index in [l] of the element that has index [i]
    in [previous]. If it is not in [l], this is the index of the one that
    replaces it: just after the element that was before it. If no element of
    [previous] is in [l], this is [i]. There is not always an element of [l] at
    this index: it can be too large. *)

(** {2 Animation} *)

val sliding :
  axis:Swipe.axis -> duration:float -> Dom_html.element Js.t -> float -> unit
(** [sliding ~axis ~duration elt] is a function to call when the place of [elt]
    in the page changed, with the distance in pixels: [elt] goes there from
    where it was, with an animation. It can be called again before the end. *)
