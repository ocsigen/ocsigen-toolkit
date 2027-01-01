[%%shared.start]

open Eliom.Content.Html
open Eliom.Content.Html.F

[%%client
open Js_of_ocaml
open Js_of_ocaml_lwt]

(* These elements, if Tab goes to them *)
let%client selector elements =
  let reachable elt = elt ^ ":not([tabindex='-1']):not(:disabled)" in
  Js.string (String.concat "," (List.map reachable elements))

let%client choices =
  selector ["a[href]"; "button"; "[role=button]"; "[role^=menuitem]"]

let%client controls =
  selector
    [ "a[href]"
    ; "button"
    ; "input"
    ; "select"
    ; "textarea"
    ; "[contenteditable]"
    ; "[tabindex]"
    ]

(* The elements of the menu that the arrows reach *)
let%client focusable menu =
  let is_visible elt =
    let style = Dom_html.window##getComputedStyle elt in
    elt##getClientRects##.length > 0
    && Js.to_string style##.visibility = "visible"
  in
  List.filter is_visible (Dom.list_of_nodeList (menu##querySelectorAll controls))

(* The mouse and the fingers open the menu in CSS. Here is the rest: the keyboard,
   and the clicks made by screen readers. The style sheet reads the state in the
   attribute aria-expanded. *)
let%client bind_menu ~button ~menu dropdown =
  let is opt elt = Js.Opt.case opt (fun () -> false) (Js.strict_equals elt) in
  let contains ancestor elt = Lib.in_ancestors ~elt ~ancestor in
  let has_focus ancestor =
    Js.Opt.case
      Dom_html.document##.activeElement
      (fun () -> false)
      (contains ancestor)
  in
  let body_has_focus () =
    Js.Opt.case
      Dom_html.document##.activeElement
      (fun () -> true)
      (fun elt ->
        Js.strict_equals elt (Dom_html.document##.body :> Dom_html.element Js.t)
      )
  in
  let is_open = ref false in
  let set_open b =
    is_open := b;
    button##setAttribute
      (Js.string "aria-expanded")
      (Js.string (string_of_bool b))
  in
  let close () =
    (* Before the menu disappears with the element that has the focus *)
    if has_focus menu then button##focus;
    set_open false
  in
  let toggle () = if !is_open then close () else set_open true in
  (* [f] chooses the element, from the ones that are before the current one (the
     nearest first), the ones that are after it, and all of them *)
  let move_focus f =
    let is_current = is Dom_html.document##.activeElement in
    let rec split before = function
      | elt :: after when is_current elt -> before, after
      | elt :: after -> split (elt :: before) after
      | [] -> [], []
    in
    let elts = focusable menu in
    let before, after = split [] elts in
    Option.iter (fun elt -> elt##focus) (f ~before ~after elts)
  in
  let first elts = List.nth_opt elts 0 in
  let last elts = first (List.rev elts) in
  Lib.bind_keys dropdown (fun ev key ->
      let on_button = is ev##.target button in
      let first_press = not (Js.to_bool ev##.repeat) in
      let open Dom_html.Keyboard_code in
      match key with
      | (Enter | Space) when on_button ->
          Some (if first_press then toggle else ignore)
      | Escape when !is_open -> Some close
      (* The key is still down after that: it must not close a popup too *)
      | Escape when not first_press -> Some ignore
      | _ when Lib.is_form_control ev##.target -> None
      | ArrowDown when not !is_open -> Some (fun () -> set_open true)
      | _ when not !is_open -> None
      | ArrowDown ->
          Some
            (fun () ->
              move_focus (fun ~before:_ ~after elts -> first (after @ elts))
            )
      | ArrowUp ->
          Some
            (fun () ->
              move_focus (fun ~before ~after:_ elts ->
                  first (before @ List.rev elts)
              )
            )
      | Home -> Some (fun () -> move_focus (fun ~before:_ ~after:_ -> first))
      | End -> Some (fun () -> move_focus (fun ~before:_ ~after:_ -> last))
      | _ -> None
  );
  (* Without the background: it keeps :hover when it is hidden, until the next move
     of the mouse *)
  let is_hovered () =
    Js.Opt.test
      (dropdown##querySelector
         (Js.string ".ot-dropdown-button:hover, .ot-dropdown-menu:hover")
      )
  in
  Lwt.async (fun () ->
      Lwt_js_events.clicks button (fun _ _ ->
          if !is_open
          then close ()
          else if not (is_hovered ())
          then (
            (* Not a mouse nor a finger. Without the focus, nothing would close the
               menu. *)
            if not (has_focus button) then button##focus;
            set_open true
          );
          Lwt.return_unit
      )
  );
  (* The choice is found before the handlers of the menu: they can remove the
     element from the page *)
  let chosen = ref false in
  let is_choice target =
    Js.Opt.case (target##closest choices) (fun () -> false) (contains menu)
  in
  Lwt.async (fun () ->
      Lwt_js_events.clicks ~use_capture:true dropdown (fun ev _ ->
          chosen :=
            !is_open && Js.Opt.case ev##.target (fun () -> false) is_choice;
          Lwt.return_unit
      )
  );
  (* This handler also fixes hover anomalies on iPad, even when it does nothing *)
  Lwt.async (fun () ->
      Lwt_js_events.clicks dropdown (fun _ _ ->
          if !chosen
          then (
            (* The body has the focus if the chosen element is not in the page any
               more *)
            if has_focus menu || body_has_focus () then button##focus;
            set_open false
          );
          Lwt.return_unit
      )
  );
  (* The menu closes when the focus leaves it. The events blur do not bubble. If
     the whole window loses the focus, the active element is still the same. *)
  Lwt.async (fun () ->
      Lwt_js_events.blurs ~use_capture:true dropdown (fun ev _ ->
          let still_inside =
            Js.Opt.case ev##.relatedTarget
              (fun () -> has_focus dropdown)
              (contains dropdown)
          in
          if not still_inside then set_open false;
          Lwt.return_unit
      )
  );
  (* The focus can come back while the menu disappears *)
  Lwt.async (fun () ->
      Lwt_js_events.focuses ~use_capture:true menu (fun _ _ ->
          if not (is_hovered ()) then set_open true;
          Lwt.return_unit
      )
  )

let%shared dropdown ?(a = []) ~menu content =
  let button =
    D.div
      ~a:
        [ a_class ["ot-dropdown-button"]
        ; a_role ["button"]
        ; a_tabindex 0
        ; a_aria "expanded" ["false"]
        ]
      content
  and menu = D.div ~a:[a_class ["ot-dropdown-menu"]] menu in
  let dropdown =
    D.div
      ~a:(a_class ["ot-dropdown"] :: a)
      [button; div ~a:[a_class ["ot-dropdown-background"]] []; menu]
  in
  ignore
    [%client
      ( bind_menu
          ~button:(To_dom.of_element ~%button)
          ~menu:(To_dom.of_element ~%menu)
          (To_dom.of_element ~%dropdown)
        : unit
      )];
  dropdown
