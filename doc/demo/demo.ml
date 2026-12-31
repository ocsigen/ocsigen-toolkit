(* The live demos of the documentation, in one client-side program without server.
   The fragment of the URL selects a demo (index.html#popup): this is what the
   frames of the documentation show. Without it, the page lists the demos. *)

open Js_of_ocaml
open Eliom.Content.Html

(* The fragment, the title and the content of each demo *)
let demos : (string * string * (unit -> Html_types.div_content elt list)) list =
  [ "autocomplete", "Ot.Autocomplete", Autocomplete.demo
  ; ( "autocomplete-multiple"
    , "Ot.Autocomplete: several values"
    , Autocomplete_multiple.demo )
  ; "buttons", "Ot.Buttons", Buttons.demo
  ; "calendar", "Ot.Calendar", Calendar.demo
  ; "carousel", "Ot.Carousel", Carousel.demo
  ; ( "carousel-sizes"
    , "Ot.Carousel: pages of different sizes"
    , Carousel_sizes.demo )
  ; ( "carousel-reactive"
    , "Ot.Carousel: a list that changes"
    , Carousel_reactive.demo )
  ; "carousel-tabs", "Ot.Carousel: tabs", Carousel_tabs.demo
  ; "carousel-wheel", "Ot.Carousel: wheel", Carousel_wheel.demo
  ; "color-picker", "Ot.Color_picker", Color_picker.demo
  ; "drawer", "Ot.Drawer", Drawer.demo
  ; "form-signup", "Ot.Form: sign-up", Form_signup.demo
  ; "form-inputs", "Ot.Form: inputs", Form_inputs.demo
  ; "icons", "Ot.Icons", Icons.demo
  ; "infinite-scroll", "Ot.Infinite_scroll", Infinite_scroll.demo
  ; "picture-uploader", "Ot.Picture_uploader", Picture_uploader.demo
  ; "popup", "Ot.Popup", Popup.demo
  ; "pulltorefresh", "Ot.Pulltorefresh", Finger.of_mouse Pulltorefresh.demo
  ; "range", "Ot.Range", Range.demo
  ; "spinner", "Ot.Spinner", Spinner.demo
  ; "swipe", "Ot.Swipe", Swipe.demo
  ; "time-picker", "Ot.Time_picker", Time_picker.demo
  ; "tip", "Ot.Tip", Tip.demo
  ; "toggle", "Ot.Toggle", Toggle.demo
  ; "tongue", "Ot.Tongue", Tongue.demo
  ]

let link (fragment, title, _) =
  F.li
    [ F.Raw.a
        ~a:[F.a_href (F.uri_of_string (fun () -> "#" ^ fragment))]
        [F.txt title]
    ]

let () =
  Eliom.Client.onload (fun () ->
      let fragment = Url.Current.get_fragment () in
      let content =
        match List.find_opt (fun (name, _, _) -> name = fragment) demos with
        | Some (_, _, demo) -> demo ()
        | None ->
            [ F.h1 [F.txt "Live demos of Ocsigen Toolkit"]
            ; F.ul (List.map link demos)
            ]
      in
      Manip.appendChildren (Manip.Elt.body ()) content;
      (* From the list to a demo, or back *)
      Dom_html.window##.onhashchange
      := Dom_html.handler (fun _ ->
          Dom_html.window##.location##reload;
          Js._true
      )
  )
