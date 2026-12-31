open Js_of_ocaml
open Eliom.Content.Html

(* Send a mouse event again, as if it came from a finger *)
let send target ev =
  let options =
    object%js
      val bubbles = Js._true
      val cancelable = Js._true
      val composed = Js._true
      val isPrimary = Js._true
      val pointerId = 1000
      val pointerType = Js.string "touch"
      val buttons = ev##.buttons
      val clientX = ev##.clientX
      val clientY = ev##.clientY
    end
  in
  let pointer_event = Js.Unsafe.global##.PointerEvent in
  let event = new%js pointer_event ev##._type options in
  ignore ((Js.Unsafe.coerce target)##dispatchEvent event : bool Js.t)

let of_mouse demo () =
  (* The mouse must not select the text *)
  let style = "user-select: none; -webkit-user-select: none" in
  let box = D.div ~a:[D.a_style style] (demo ()) in
  (* The element where the button was pressed *)
  let target = ref None in
  let on node event f =
    ignore
      ( Dom_html.addEventListener node event
          (Dom_html.handler (fun ev ->
               if Js.to_string ev##.pointerType = "mouse" then f ev;
               Js._true
           )
          )
          Js._true
        : Dom_html.event_listener_id
      )
  in
  let forward ev = Option.iter (fun target -> send target ev) !target in
  on (To_dom.of_div box) Dom_html.Event.pointerdown (fun ev ->
      if ev##.button = 0
      then (
        target := Js.Opt.to_option ev##.target;
        forward ev
      )
  );
  on Dom_html.document Dom_html.Event.pointermove forward;
  let release ev =
    forward ev;
    target := None
  in
  on Dom_html.document Dom_html.Event.pointerup release;
  on Dom_html.document Dom_html.Event.pointercancel release;
  [box]
