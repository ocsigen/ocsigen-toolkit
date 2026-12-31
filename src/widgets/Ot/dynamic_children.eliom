open%client Js_of_ocaml
open%client ReactiveData

type%server contents

type%client contents =
  { initial : Dom.node Js.t list list option
  ; changes : Dom.node Js.t list RList.msg React.E.t
  }

(* If it is false, the list on client side is not the one of the page sent by
   the server *)
let%server is_synced = Eliom.Shared.ReactiveData.RList.synced
let%client is_synced _ = true

let%client make_contents ~synced nodes list =
  { initial = (if synced then None else Some (List.map nodes (RList.value list)))
  ; changes = React.E.map (RList.map_msg nodes) (RList.event list)
  }

let%client of_node = Eliom.Content.Html.To_dom.of_node

let%shared contents list =
  let synced = is_synced list in
  [%client.unsafe
    (make_contents ~synced:~%synced (List.map of_node) ~%list : contents)]

let%shared single_contents list =
  let synced = is_synced list in
  [%client.unsafe
    (make_contents ~synced:~%synced (fun elt -> [of_node elt]) ~%list : contents)]

let%client is_node node other =
  Js.Opt.case other
    (fun () -> false)
    (Js.strict_equals (node : Dom_html.element Js.t :> Dom.node Js.t))

let%client changes ~node_of ~make children {changes; _} =
  let current = ref children in
  let child_of content =
    let contains child =
      List.exists (fun n -> is_node (node_of child) n##.parentNode) content
    in
    match List.find_opt contains !current with
    | Some child -> child
    | None -> make content
  in
  let l =
    RList.from_event children (React.E.map (RList.map_msg child_of) changes)
  in
  React.E.map
    (fun _ ->
      current := RList.value l;
      !current
    )
    (RList.event l)

let%client replace container ~previous children =
  List.iter
    (fun node ->
      if not (List.exists (Js.strict_equals node) children)
      then Dom.removeChild container node
    )
    previous;
  let rec put next = function
    | [] -> ()
    | node :: following when is_node node next ->
        put node##.nextSibling following
    | node :: following as nodes -> (
      match Js.Opt.to_option next with
      | Some child when is_node node child##.nextSibling ->
          (* [child] goes further *)
          Dom.removeChild container child;
          put (Js.some (node :> Dom.node Js.t)) nodes
      | Some _ | None ->
          Dom.insertBefore container node next;
          put next following
    )
  in
  put container##.firstChild children

let%client fill ~class_ content elt =
  elt##.className := Js.string class_;
  List.iter (Dom.appendChild elt) content;
  (elt :> Dom_html.element Js.t)

let%client index_of x l =
  let rec find i = function
    | [] -> None
    | y :: _ when y == x -> Some i
    | _ :: l -> find (i + 1) l
  in
  find 0 l

let%client nth l i = if i < 0 then None else List.nth_opt l i

let%client follow ~previous l i =
  let new_index x = index_of x l in
  match Option.bind (nth previous i) new_index with
  | Some i -> i
  | None -> (
      let before = List.rev (List.filteri (fun j _ -> j < i) previous) in
      match List.find_map new_index before with
      | Some i -> i + 1
      | None ->
          (* If all the elements are new, it keeps its index *)
          if List.exists (fun x -> List.memq x l) previous then 0 else i
    )

let%client sliding ~axis ~duration elt =
  (* The distance from the place that it leaves to its place in the page *)
  let gap = ref 0. in
  let mobile =
    Swipe.create elt ~transform:(fun offset ->
        Swipe.translate axis (offset -. !gap)
    )
  in
  fun distance ->
    gap := distance;
    Swipe.move ~duration ~by:distance mobile (fun () -> gap := 0.)
