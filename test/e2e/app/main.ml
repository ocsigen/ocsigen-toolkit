(* The page of the browser tests: the hash of the URL selects the widget. The
   tests read the state of the widgets in the elements created by [show]. *)

open Js_of_ocaml
open Eliom.Content.Html

let show id signal = F.p ~a:[F.a_id id] [R.txt signal]
let show_int id signal = show id (React.S.map string_of_int signal)

(* A counter of the calls of a function *)
let counter () =
  let count, set = React.S.create 0 in
  count, fun () -> set (React.S.value count + 1)

let button id f = F.button ~a:[F.a_id id; F.a_onclick (fun _ -> f ())] [F.txt id]

(* A function [wait], whose calls end with the button "answer" or "fail". The last
   call ends first. *)
let calls_ended_by_buttons () =
  let waiting = ref [] in
  let wait () =
    let result, resolver = Lwt.wait () in
    waiting := resolver :: !waiting;
    result
  in
  let resolve f () =
    let resolvers = !waiting in
    waiting := [];
    List.iter f resolvers
  in
  ( wait
  , [ button "answer" (resolve (fun resolver -> Lwt.wakeup resolver ()))
    ; button "fail"
        (resolve (fun resolver -> Lwt.wakeup_exn resolver (Failure "On purpose"))
        )
    ] )

let colours = ["tomato"; "gold"; "mediumseagreen"; "steelblue"]

type city = {name : string; country : string}

let display_city {name; country} = name ^ " " ^ country

(* For "p", more cities than what the list displays without scrolling. Two cities
   have the same name. *)
let cities =
  let country country = List.map (fun name -> {name; country}) in
  country "FR" ["Paris"; "Pau"; "Perpignan"; "Poitiers"]
  @ country "IT" ["Palermo"; "Parma"; "Perugia"; "Pescara"; "Pisa"]
  @ country "PT" ["Peniche"; "Pombal"; "Porto"]
  @ country "PL" ["Poznan"]
  @ country "CZ" ["Pilsen"; "Prague"]
  @ country "NO" ["Oslo"] @ country "ES" ["Valencia"] @ country "VE" ["Valencia"]

let find_cities text =
  let prefix = String.lowercase_ascii text in
  List.filter
    (fun {name; _} -> String.starts_with ~prefix (String.lowercase_ascii name))
    cities

(* A form that contains the widget returned by [make search]. If [manual], the
   searches wait for the button "answer" or "fail", and the last one gets its
   result first. *)
let autocomplete_form ?(manual = false) ~find make =
  let texts, set_texts = React.S.create [] in
  let submitted, on_submit = counter () in
  let wait, buttons = calls_ended_by_buttons () in
  let search text =
    set_texts (React.S.value texts @ [text]);
    Lwt.map (fun () -> find text) (if manual then wait () else Lwt.return_unit)
  in
  let widget, state = make search in
  F.Raw.form
    ~a:[F.a_onsubmit (fun ev -> Dom.preventDefault ev; on_submit ())]
    [widget; F.button ~a:[F.a_id "submit"] [F.txt "submit"]]
  :: buttons
  @ show "searches" (React.S.map (String.concat ",") texts)
    :: show_int "submitted" submitted
    :: state

let autocomplete_input ~readonly =
  F.a_id "input" :: (if readonly then [F.a_readonly ()] else [])

let autocomplete_page
    ?(delay = 0.)
    ?min_length
    ?of_string
    ?value
    ?(readonly = false)
    ?(on_change = ignore)
    ?manual
    () =
  autocomplete_form ?manual ~find:find_cities (fun search ->
      let widget, _, (value, set) =
        Ot.Autocomplete.make
          ~a_inp:(autocomplete_input ~readonly)
          ~delay ?min_length ?of_string
          ~render:(fun {name; country} ->
            [F.txt (name ^ " "); F.b [F.txt country]]
          )
          ?value
          ~to_string:(fun {name; _} -> name)
          search
      in
      let dom = To_dom.of_element widget in
      Eliom.Lib.Dom_reference.retain dom
        ~keep:(React.E.map (fun _ -> on_change ()) (React.S.changes value));
      let outside, on_outside = counter () in
      Lwt.async (fun () ->
          Lwt.map (fun _ -> on_outside ()) (Ot.Lib.click_outside dom)
      );
      ( widget
      , [ show "value"
            (React.S.map (Option.fold ~none:"none" ~some:display_city) value)
        ; show_int "outside" outside
        ; button "set" (fun () -> set (Some {name = "London"; country = "GB"}))
        ; button "clear" (fun () -> set None)
        ] )
  )

(* Values that cannot be compared with [=] *)
let autocomplete_functions_page () =
  let find _ = ["one\nline", succ; "two\nlines", pred] in
  autocomplete_form ~find (fun search ->
      let widget, _, (value, _) =
        Ot.Autocomplete.make
          ~a_inp:(autocomplete_input ~readonly:false)
          ~delay:0.
          ~equal:(fun (x, _) (y, _) -> x = y)
          ~to_string:fst search
      in
      let result = function
        | None -> "none"
        | Some (_, f) -> string_of_int (f 1)
      in
      widget, [show "value" (React.S.map result value)]
  )

let autocomplete_popup_page () =
  let open_popup () =
    Lwt.async (fun () ->
        Lwt.map ignore
          (Ot.Popup.popup ~close_on_escape:true (fun _ ->
               Lwt.return (F.div (autocomplete_page ~manual:true ()))
           )
          )
    )
  in
  [button "open" open_popup]

let autocomplete_multiple_page
    ?min_length
    ?max
    ?equal
    ?of_string
    ?remove_label
    ?(value = [])
    ?(readonly = false)
    ?manual
    () =
  autocomplete_form ?manual ~find:find_cities (fun search ->
      let widget, _, (values, set) =
        Ot.Autocomplete.make_multiple
          ~a:[F.a_id "widget"]
          ~a_inp:(autocomplete_input ~readonly)
          ~delay:0. ?min_length ?max ?equal ?of_string ?remove_label
          ~value:(List.filter (fun {name; _} -> List.mem name value) cities)
          ~to_string:(fun {name; _} -> name)
          search
      in
      let names l = String.concat "," (List.map (fun {name; _} -> name) l) in
      let set_button n =
        button (Printf.sprintf "set%d" n) (fun () ->
            set (List.filteri (fun i _ -> i < n) cities)
        )
      in
      ( widget
      , show "value" (React.S.map names values) :: List.map set_button [1; 2; 3]
      )
  )

(* Accepts the e-mail addresses, and raises an exception for "pa" *)
let email name =
  if name = "pa"
  then failwith "On purpose"
  else if String.contains name '@'
  then Some {name; country = "-"}
  else None

let any_city name = Some {name; country = "-"}
let focus_submit () = (Dom_html.getElementById "submit")##focus

let page ?(content = []) ?(style = "height: 150px") i colour =
  D.div
    ~a:
      [ F.a_id (Printf.sprintf "page%d" i)
      ; F.a_style (Printf.sprintf "%s; background: %s" style colour)
      ]
    content

let carousel
    ?(a = []) ?vertical ?position ?disabled ?full_height ?page_size pages =
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; pos_post; swipe_pos; vis_elts} =
    Ot.Carousel.make ~a:(F.a_id "carousel" :: a) ?vertical ?position ?disabled
      ?full_height ?page_size ~update pages
  in
  ( elt
  , pos
  , change
  , [ show_int "pos" pos
    ; show_int "pos_post" pos_post
    ; show_int "vis_elts" vis_elts
    ; show "swipe_pos" (React.S.map (Printf.sprintf "%.2f") swipe_pos)
    ; button "last" (fun () -> change (`Goto (List.length pages - 1)))
    ; button "next" (fun () -> change `Next)
    ; button "prev" (fun () -> change `Prev)
    ] )

let carousel_page ?vertical () =
  let disabled, set_disabled = React.S.create false in
  let elt, _, _, state =
    carousel ?vertical ~disabled (List.mapi page colours)
  in
  (elt :> Html_types.div_content elt)
  :: button "disable" (fun () -> set_disabled true)
  :: state

(* A carousel in an element that listens to the arrow keys, with controls that
   use these keys *)
let arrow_keys_page ?vertical () =
  let elt, _, change, state = carousel ?vertical (List.mapi page colours) in
  let changes, on_change = counter () in
  let change c = on_change (); change c in
  let calendar, _ = Ot.Calendar.make_date_picker ~init:(2026, 12, 20) () in
  let option text = F.option (F.txt text) in
  let box =
    D.div
      ~a:[F.a_id "box"; F.a_tabindex 0]
      [ elt
      ; F.input ~a:[F.a_id "input"; F.a_value "text"] ()
      ; F.select ~a:[F.a_id "select"] (List.map option ["a"; "b"; "c"])
      ; calendar
      ]
  in
  Lwt.async (fun () ->
      Ot.Carousel.bind_arrow_keys ?vertical ~change (To_dom.of_div box)
  );
  box :: show_int "changes" changes :: state

(* An event arrives before the carousel is in the page *)
let early_page () =
  let elt, _, change, state = carousel (List.mapi page colours) in
  change (`Goto 2);
  (elt :> Html_types.div_content elt) :: state

(* Pages of different sizes in a carousel of 300px (150px if it is vertical) *)
let variable_pages ?(vertical = false) sizes =
  let property = if vertical then "height" else "width" in
  let page i size =
    let style = Printf.sprintf "%s: %dpx; min-height: 100%%" property size in
    page ~style i (List.nth colours (i mod List.length colours))
  in
  List.mapi page sizes

let variable_carousel ?vertical ?position sizes =
  carousel ?vertical ?position ~page_size:`Variable
    (variable_pages ?vertical sizes)

let variable_page ?vertical ?position sizes =
  let elt, _, change, state = variable_carousel ?vertical ?position sizes in
  let goto i _ =
    button (Printf.sprintf "goto%d" i) (fun () -> change (`Goto i))
  in
  ((elt :> Html_types.div_content elt) :: List.mapi goto sizes) @ state

(* What the browser displays before the program starts, when the server generates
   the page *)
let static_page ~position sizes =
  let elt, _, _, _ = variable_carousel ~position sizes in
  let container = D.div [] in
  Dom.appendChild
    (To_dom.of_element container)
    ((To_dom.of_element elt)##cloneNode Js._true);
  [container]

let sizes = [120; 260; 90; 200; 60; 100]

(* Only the pages that were visible are loaded *)
let lazy_page ?page_size ?make_page_attribute class_ =
  let generator i colour () = Lwt.return (page i colour) in
  let container = D.div [] in
  let update, change = React.E.create () in
  Lwt.async (fun () ->
      Lwt.map
        (fun {Ot.Carousel.elt; _} -> Manip.appendChild container elt)
        (Ot.Carousel.make_lazy
           ~a:[F.a_id "carousel"; F.a_class [class_]]
           ?page_size ?make_page_attribute ~update
           (List.mapi generator colours)
        )
  );
  [container; button "next" (fun () -> change `Next)]

(* It is not possible to choose the transformation with pages of variable size *)
let transform_page () =
  let message =
    try
      ignore
        (Ot.Carousel.make ~page_size:`Variable
           ~make_transform:(fun ~vertical:_ ?delta:_ _ -> "none")
           (variable_pages sizes)
        );
      "no exception"
    with Invalid_argument _ -> "Invalid_argument"
  in
  [F.p ~a:[F.a_id "message"] [F.txt message]]

(* Two carousels: each one follows the other *)
let synchronized_page ?position ?page_size make_pages =
  let elt, pos, change, state = carousel ?position ?page_size (make_pages ()) in
  let update, change' = React.E.create () in
  let other = Ot.Carousel.make ?position ?page_size ~update (make_pages ()) in
  let follow pos change =
    React.E.map (fun pos -> change (`Goto pos)) (React.S.changes pos)
  in
  let other_elt = other.Ot.Carousel.elt in
  Eliom.Lib.Dom_reference.retain
    (To_dom.of_element other_elt)
    ~keep:(follow pos change', follow other.Ot.Carousel.pos change);
  (elt :> Html_types.div_content elt)
  :: (other_elt :> Html_types.div_content elt)
  :: state

(* A carousel in the second page of another one *)
let nested_page () =
  let inner =
    Ot.Carousel.make ~a:[F.a_id "inner"] [page 10 "white"; page 11 "lightgrey"]
  in
  let pages =
    [ page 0 "tomato"
    ; page
        ~content:[(inner.Ot.Carousel.elt :> Html_types.div_content elt)]
        1 "gold"
    ; page 2 "steelblue"
    ]
  in
  let elt, _, _, state = carousel pages in
  (elt :> Html_types.div_content elt)
  :: show_int "inner_pos" inner.Ot.Carousel.pos
  :: state

(* A wheel with [length] elements, 100px below the top of the page *)
let wheel_page ?loop ?allow_overswipe ?faces length () =
  let update, change = React.E.create () in
  let elt, pos, swipe_pos =
    Ot.Carousel.wheel
      ~a:[F.a_id "carousel"]
      ?loop ?allow_overswipe ?faces ~update
      (List.init length (fun i -> F.div [F.txt (Printf.sprintf "face %d" i)]))
  in
  let vis_elts = React.S.const 1 in
  [ (elt :> Html_types.div_content elt)
  ; Ot.Carousel.previous ~a:[F.a_id "prev"] ?loop ~change ~pos []
  ; Ot.Carousel.next ~a:[F.a_id "next"] ?loop ~change ~pos ~vis_elts ~length []
  ; button "first" (fun () -> change (`Goto 0))
  ; button "last" (fun () -> change (`Goto (length - 1)))
  ; show_int "pos" pos
  ; show "swipe_pos" (React.S.map (Printf.sprintf "%.2f") swipe_pos)
  ]

let ribbon_page ?position () =
  let elt, pos, change, state = carousel ?position (List.mapi page colours) in
  let title i _ =
    [F.div ~a:[F.a_style "width: 200px"] [F.txt (string_of_int i)]]
  in
  [ F.div
      ~a:[F.a_id "ribbon"; F.a_style "width: 300px; overflow: hidden"]
      [Ot.Carousel.ribbon ~change ~pos (List.mapi title colours)]
  ; elt
  ]
  @ state

(* A button created again at the end of each move, and bullets created again when
   the number of visible pages changes *)
let created_widgets_page () =
  let update, change = React.E.create () in
  let {Ot.Carousel.elt; pos; pos_post; vis_elts; _} =
    Ot.Carousel.make
      ~a:[F.a_id "carousel"; F.a_class ["half"]]
      ~update (List.mapi page colours)
  in
  let length = List.length colours in
  let bullets size =
    F.div
      ~a:[F.a_id (Printf.sprintf "bullets%d" size)]
      [Ot.Carousel.bullets ~change ~pos ~length ()]
  in
  let next _ =
    F.div
      [ Ot.Carousel.next
          ~a:[F.a_id "next"]
          ~change ~pos ~vis_elts ~length
          [F.txt "next"]
      ]
  in
  [ (elt :> Html_types.div_content elt)
  ; R.node (React.S.map ~eq:( == ) next pos_post)
  ; R.node (React.S.map ~eq:( == ) bullets vis_elts)
  ; show_int "pos" pos
  ; show_int "pos_post" pos_post
  ]

(* A carousel with a list of colours, that the tests change with functions of
   the window. [history] contains the current pages, one after the other: there
   is "none" if the position was not in the list. *)
let reactive_page
    ?vertical
    ?page_size
    ?position
    ?full_height
    ?(class_ = "")
    ?(height = 150)
    ?(sizes = [])
    colours
    () =
  let module RList = ReactiveData.RList in
  let data, handle = RList.create colours in
  let update, change = React.E.create () in
  let make_page colour =
    let size =
      match List.assoc_opt colour sizes with
      | None -> Printf.sprintf "height: %dpx" height
      | Some size ->
          if vertical = Some true
          then Printf.sprintf "height: %dpx" size
          else Printf.sprintf "width: %dpx; height: %dpx" size height
    in
    F.div
      ~a:
        [ F.a_id colour
        ; F.a_style (Printf.sprintf "%s; background: %s" size colour)
        ]
      []
  in
  let {Ot.Carousel.elt; pos; pos_post; swipe_pos; vis_elts} =
    Ot.Carousel.Reactive.make
      ~a:[F.a_id "carousel"; F.a_class [class_]]
      ?vertical ?page_size ?position ?full_height ~update
      (RList.map make_page data)
  in
  let list = RList.signal data in
  let length = React.S.map List.length list in
  let ribbon =
    Ot.Carousel.Reactive.ribbon
      ~a:[F.a_id "ribbon"]
      ~change ~pos ~size:vis_elts ~cursor:swipe_pos
      (RList.map
         (fun colour -> [F.span ~a:[F.a_id ("title-" ^ colour)] [F.txt colour]])
         data
      )
  in
  let current =
    React.S.l2
      (fun colours pos ->
        Option.value (List.nth_opt colours pos) ~default:"none"
      )
      list pos
  in
  let history =
    React.S.fold
      (fun history colour -> history ^ " " ^ colour)
      (React.S.value current) (React.S.changes current)
  in
  let index colour =
    let rec find i = function
      | [] -> raise Not_found
      | c :: l -> if c = colour then i else find (i + 1) l
    in
    find 0 (RList.value data)
  in
  (* For the tests, which need to choose when the list changes *)
  let export name f =
    Js.Unsafe.set Js.Unsafe.global (Js.string name) (Js.wrap_callback f)
  in
  let colour = Js.to_string in
  export "insert" (fun c i -> RList.insert (colour c) i handle);
  export "remove" (fun c -> RList.remove (index (colour c)) handle);
  export "move" (fun c offset -> RList.move (index (colour c)) offset handle);
  export "replace" (fun c c' ->
      RList.update (colour c') (index (colour c)) handle
  );
  export "setList" (fun colours ->
      RList.set handle (String.split_on_char ' ' (Js.to_string colours))
  );
  export "goto" (fun i -> change (`Goto i));
  [ ribbon
  ; (elt :> Html_types.div_content elt)
  ; Ot.Carousel.Reactive.bullets
      ~a:[F.a_id "bullets"]
      ~change ~pos ~length ~size:vis_elts ()
  ; Ot.Carousel.previous ~a:[F.a_id "prev"] ~change ~pos []
  ; Ot.Carousel.Reactive.next
      ~a:[F.a_id "next"]
      ~change ~pos ~vis_elts ~length []
  ; show_int "pos" pos
  ; show_int "pos_post" pos_post
  ; show_int "vis_elts" vis_elts
  ; show "swipe_pos" (React.S.map (Printf.sprintf "%.2f") swipe_pos)
  ; show "current" current
  ; show "history" history
  ]

(* The elements themselves are in the list, without [RList.map] *)
let reactive_elements_page () =
  let module RList = ReactiveData.RList in
  let elts = List.mapi page colours in
  let data, handle = RList.create elts in
  let {Ot.Carousel.elt; pos; _} =
    Ot.Carousel.Reactive.make ~a:[F.a_id "carousel"] data
  in
  [ (elt :> Html_types.div_content elt)
  ; button "reverse" (fun () -> RList.set handle (List.rev (RList.value data)))
  ; button "remove-first" (fun () ->
        RList.set handle (List.tl (RList.value data))
    )
  ; show_int "pos" pos
  ]

let drawer_page
    ?transition_duration ?opened ?wrap_close ?wrap_open ?(content = []) position
    =
  let closed, on_close = counter () in
  let openings, on_open = counter () in
  let drawer, open_, close =
    Ot.Drawer.drawer
      ~a:[F.a_id "background"]
      ?transition_duration ~position ?opened ?wrap_close ?wrap_open
      ~onclose:on_close ~onopen:on_open
      (F.p [F.txt "Content of the drawer"] :: content)
  in
  [ drawer
  ; F.div
      ~a:[F.a_style "padding-top: 200px"]
      [ button "open" open_
      ; button "close" close
      ; show_int "closed" closed
      ; show_int "opened" openings
      ]
  ]

(* The menu does not reach the bottom of the page *)
let buttons_page () =
  [ Ot.Buttons.dropdown
      ~a:[F.a_id "dropdown"]
      ~menu:[F.p [F.txt "Menu"]]
      [F.txt "Open the menu"]
  ]

(* The buttons of the menu show their name in "chosen". The last one asks a question
   in a popup. *)
let dropdown_page () =
  let chosen, choose = React.S.create "nothing" in
  let item name = button name (fun () -> choose name) in
  let ask () =
    Lwt.async (fun () ->
        Lwt.map ignore
          (Ot.Popup.prompt [F.txt "New name?"] [F.txt "OK"] [F.txt "Cancel"])
    )
  in
  [ button "before" ignore
  ; Ot.Buttons.dropdown
      ~a:[F.a_id "dropdown"; F.a_style "width: 100px"]
      ~menu:
        [ item "open"
        ; F.p [F.txt "Some text"]
        ; F.input ~a:[F.a_id "search"] ()
        ; F.Raw.button ~a:[F.a_disabled ()] [F.txt "disabled"]
        ; item "delete"
        ; button "rename" ask
        ]
      [F.txt "File"]
  ; button "after" ignore
  ; show "chosen" chosen
  ]

let dropdown_popup_page () =
  let open_popup () =
    Lwt.async (fun () ->
        Lwt.map ignore
          (Ot.Popup.popup ~close_on_escape:true (fun _ ->
               Lwt.return (F.div (dropdown_page ()))
           )
          )
    )
  in
  [button "popup" open_popup]

(* One button for each side of the tip *)
let tip_page () =
  let tip id side =
    let show ev =
      Js.Opt.iter ev##.currentTarget (fun origin ->
          ignore
            (Ot.Tip.display ~side ~origin
               ~content:(fun _ -> [F.div [F.txt "A short text"]])
               ()
            )
      )
    in
    F.button ~a:[F.a_id id; F.a_onclick show] [F.txt "?"]
  in
  [ F.div
      ~a:[F.a_style "padding: 100px 180px"]
      [tip "left" `Left; tip "right" `Right; tip "center" `Center]
  ]

let toggle_page () =
  let update, set = React.E.create () in
  let toggle, up =
    Ot.Toggle.make ~up_txt:"On" ~down_txt:"Off" ~label:"Light" ~update ()
  in
  [ button "before" ignore
  ; toggle
  ; button "after" ignore
  ; show "up" (React.S.map string_of_bool up)
  ; button "set-up" (fun () -> set true)
  ]

let range_page () =
  let range, value =
    Ot.Range.make ~f:(Printf.sprintf "item %d") ~lb:3 ~label:"Item"
      ~label_up:"Next item" ~label_down:"Previous item" 6
  in
  [button "before" ignore; range; button "after" ignore; show_int "value" value]

let color_picker_page () =
  let update, set = React.E.create () in
  let picker, color = Ot.Color_picker.make ~hsv:(210, 0.8, 0.8) ~update () in
  let text (hue, saturation, value) =
    Printf.sprintf "%d %.2f %.2f" hue saturation value
  in
  [ button "before" ignore
  ; picker
  ; button "after" ignore
  ; show "color" (React.S.map text color)
  ; button "red" (fun () -> set (359, 1., 1.))
  ; button "black" (fun () -> set (0, 0., 0.))
  ; button "negative" (fun () -> set (-3, 1., 1.))
  ]

let picture_uploader_page ?ratio () =
  let sent, set_sent = React.S.create "nothing" in
  let upload ?progress:_ ?cropping _ =
    let top, right, bottom, left =
      Option.fold ~none:(0., 0., 0., 0.) ~some:React.S.value cropping
    in
    set_sent (Printf.sprintf "%.0f %.0f %.0f %.0f" top right bottom left);
    Lwt.return_unit
  in
  let form =
    Lwt.map
      (fun form -> [form])
      (Ot.Picture_uploader.mk_form ~crop:ratio
         ~input:([], [F.txt "Choose"])
         ~submit:([], [F.txt "Send"])
         upload
      )
  in
  [ F.div
      ~a:[F.a_style "width: 200px; margin: 20px"]
      [Ot.Spinner.with_spinner_no_lwt form]
  ; show "sent" sent
  ]

let form_page () =
  let number id (widget, value) =
    let text = function Ok n -> string_of_int n | Error () -> "error" in
    F.div ~a:[F.a_id id] [widget; show (id ^ "-value") (React.S.map text value)]
  in
  let search, (raw, debounced, set) = Ot.Form.debounced_input ~delay:1. () in
  let box, _ = Ot.Form.checkbox [F.txt "I agree"] in
  [ number "bounds" (Ot.Form.int_input ~min:1 ~max:10 5)
  ; number "no-bound" (Ot.Form.int_input 5)
  ; F.div ~a:[F.a_id "search"] [search]
  ; show "raw" raw
  ; show "debounced" debounced
  ; button "set" (fun () -> set "from the program")
  ; box
  ]

(* Buttons that open popups. "answers" shows the answers of the prompts. It is at
   the end: above the screen, a new line would move the scroll position. *)
let popup_page () =
  let answers, set_answers = React.S.create [] in
  let open_button id f =
    button id (fun () -> Lwt.async (fun () -> Lwt.map ignore (f ())))
  in
  let prompt ?a_inp ?value () =
    Lwt.map
      (fun answer ->
        let answer =
          Option.fold ~none:"none" ~some:(Printf.sprintf "[%s]") answer
        in
        set_answers (React.S.value answers @ [answer])
      )
      (Ot.Popup.prompt
         ~a:[F.a_id "prompt"; F.a_class ["mine"]]
         ?a_inp ?value
         [F.txt "Your name?"]
         [F.txt "OK"]
         [F.txt "Cancel"]
      )
  in
  let confirm () =
    Ot.Popup.confirm
      ~a:[F.a_id "confirm"]
      [F.txt "Sure?"]
      [F.txt "Yes"]
      [F.txt "No"]
  in
  let popup ?close_on_background_click ?confirmation_onclose () =
    Ot.Popup.popup
      ~a:[F.a_id "popup"]
      ~close_button:[F.txt "x"]
      ?close_on_background_click ?confirmation_onclose
      (fun _ ->
        Lwt.return
          (F.div
             [ F.p ~a:[F.a_id "text"] [F.txt "content"]
             ; F.p
                 ~a:[F.a_id "stops"; F.a_onmousedown Dom_html.stopPropagation]
                 [F.txt "stops mousedown"]
             ; open_button "inner-prompt" (fun () -> prompt ())
             ; open_button "inner-confirm" confirm
             ]
          )
      )
  in
  let refuse () =
    Lwt.map
      (fun _ -> false)
      (Ot.Popup.popup
         ~a:[F.a_id "message"]
         ~close_button:[F.txt "x"]
         (fun _ -> Lwt.return (F.p [F.txt "Not saved"]))
      )
  in
  [ open_button "ask" (fun () -> prompt ~value:"Ada" ())
  ; open_button "ask-required" (fun () -> prompt ~a_inp:[F.a_required ()] ())
  ; open_button "open" (fun () -> popup ())
  ; open_button "open-background" (fun () ->
        popup ~close_on_background_click:true ()
    )
  ; open_button "open-confirm" (fun () ->
        popup ~close_on_background_click:true ~confirmation_onclose:confirm ()
    )
  ; open_button "open-refuse" (fun () -> popup ~confirmation_onclose:refuse ())
  ; F.div ~a:[F.a_style "height: 3000px"] []
  ; show "answers" (React.S.map (String.concat ",") answers)
  ]

(* A drawer inside another one, and a button that takes the focus when the first
   one opens *)
let drawer_focus_page () =
  let first =
    D.button ~a:[D.a_id "first"; D.a_class ["first"]] [D.txt "first"]
  in
  let inner, _, _ =
    Ot.Drawer.drawer
      ~a:[F.a_id "inner"]
      ~position:`Right
      [button "second" ignore]
  in
  drawer_page
    ~wrap_open:(fun open_ () ->
      open_ ();
      (To_dom.of_button first)##focus
    )
    ~content:[first; inner] `Left

let tongue_page ?side ?(stops = [`Px 70; `Px 300; `Full_content]) () =
  let update, set = React.E.create () in
  let show_stop id s =
    show id
      (React.S.map
         (function
           | `Px n -> Printf.sprintf "%dpx" n
           | `Percent n -> Printf.sprintf "%d%%" n
           | `Full_content -> "full"
           )
         s
      )
  in
  let tongue =
    Ot.Tongue.tongue
      ~a:[F.a_id "tongue"]
      ~update ?side ~stops
      [ F.div
          ~a:[F.a_style "height: 500px; min-width: 350px"]
          [F.txt "Content of the tongue"]
      ]
  in
  [ (tongue.Ot.Tongue.elt :> Html_types.div_content elt)
  ; button "px70" (fun () -> set (`Px 70))
  ; button "px300" (fun () -> set (`Px 300))
  ; show_stop "before" tongue.Ot.Tongue.stop_signal_before
  ; show_stop "after" tongue.Ot.Tongue.stop_signal_after
  ; show_int "swipe_pos" tongue.Ot.Tongue.swipe_pos
  ]

(* An element that can be moved 100px to the left, in the first page of a
   carousel *)
let swipe_page () =
  let starts, on_start = counter () in
  let ends, on_end = counter () in
  let elt =
    D.div
      ~a:
        [ F.a_id "swipeable"
        ; F.a_style
            "position: relative; left: 0; height: 100px; background: white"
        ]
      [F.txt "swipe me"]
  in
  let move =
    Ot.Swipe.bind
      ~min:(fun () -> -100.)
      ~max:(fun () -> 0.)
      ~compute_final_pos:(fun ~velocity:_ pos ->
        if pos < -50. then -100. else 0.
      )
      ~onstart:(fun _ -> on_start ())
      ~onend:(fun _ -> on_end ())
      elt
  in
  let pages =
    List.mapi
      (fun i -> page ?content:(if i = 0 then Some [elt] else None) i)
      colours
  in
  let carousel, _, _, state = carousel pages in
  (carousel :> Html_types.div_content elt)
  :: button "back" (fun () -> move 0.)
  :: show_int "starts" starts :: show_int "ends" ends :: state

(* An element with a function that raises an exception when it is released *)
let raising_page () =
  let elt =
    D.div
      ~a:[F.a_id "swipeable"; F.a_style "height: 100px; background: gold"]
      [F.txt "swipe me"]
  in
  let _move =
    Ot.Swipe.bind
      ~compute_final_pos:(fun ~velocity:_ x ->
        if x < 0. then failwith "On purpose" else x
      )
      elt
  in
  [elt]

(* The example of the manual *)
let close_with_swipe panel on_close =
  let panel = To_dom.of_element panel in
  let swipe = Ot.Swipe.create panel ~transform:(Ot.Swipe.translate `Y) in
  let closed = ref false in
  Ot.Swipe.gesture ~axis:`Y
    ~enabled:(fun () -> not !closed)
    ~range:(fun () -> 0., infinity)
    ~onend:(fun ~velocity y ->
      let height = float panel##.offsetHeight in
      if y +. (0.2 *. velocity) > height /. 2.
      then (
        closed := true;
        Ot.Swipe.move ~velocity ~by:height ~onend:on_close swipe (fun () ->
            panel##.style##.transform := Js.string (Ot.Swipe.translate `Y height)
        )
      )
    )
    panel swipe

let panel_page () =
  let closed, on_close = counter () in
  let panel =
    D.div
      ~a:
        [ F.a_id "panel"
        ; F.a_style
            "position: fixed; bottom: 0; width: 100%; height: 200px; \
             background: gold"
        ]
      [F.txt "Swipe me down to close me"]
  in
  close_with_swipe panel on_close;
  [panel; show_int "closed" closed]

(* An element that a mouse can move, with a button inside *)
let mouse_page () =
  let clicks, on_click = counter () in
  let elt =
    D.div
      ~a:[F.a_id "swipeable"; F.a_style "height: 100px; background: gold"]
      [button "inside" on_click]
  in
  let _move =
    Ot.Swipe.bind ~axis:`Y ~mouse:true
      ~compute_final_pos:(fun ~velocity:_ y -> y)
      elt
  in
  [elt; show_int "clicks" clicks]

(* A carousel with an element that the browser can scroll in its first page *)
let scroll_page () =
  let scrollable =
    F.div
      ~a:[F.a_id "scrollable"; F.a_style "overflow-x: auto; height: 100px"]
      [F.div ~a:[F.a_style "width: 400px"] [F.txt "scroll me"]]
  in
  let pages =
    List.mapi
      (fun i -> page ?content:(if i = 0 then Some [scrollable] else None) i)
      colours
  in
  let carousel, _, _, state = carousel pages in
  (carousel :> Html_types.div_content elt) :: state

let pull_page ?header ?(fail = false) () =
  let refreshed, on_refresh = counter () in
  [ Ot.Pulltorefresh.make ?header ~app_only:false ~dragThreshold:15.
      ~a:[F.a_id "pull"]
      ~content:
        (F.div
           ~a:[F.a_id "content"; F.a_style "height: 1500px; background: gold"]
           [show_int "refreshed" refreshed]
        )
      (fun () ->
        on_refresh ();
        if fail then failwith "No network" else Lwt.return_true
      )
  ]

let show_date id date =
  show id
    (React.S.map
       (fun (year, month, day) -> Printf.sprintf "%04d-%02d-%02d" year month day)
       date
    )

let date_picker ?init ?period () =
  let update, set = React.E.create () in
  let calendar, date = Ot.Calendar.make_date_picker ?init ?period ~update () in
  [ calendar
  ; show_date "date" date
  ; button "update" (fun () -> set (2030, 2, 14))
  ]

let calendar_period_page () =
  date_picker ~init:(2026, 12, 20)
    ~period:CalendarLib.Date.(make 2026 10 15, make 2027 3 10)
    ()

(* The calendar of a list of events: only their days can be chosen *)
let calendar_highlight_page ?(answer = Lwt.return_unit) () =
  let date, set = React.S.create (0, 0, 0) in
  let highlight year month =
    let days =
      match year, month with
      | 2026, 12 -> [4; 11; 18]
      | 2027, 1 -> [8]
      | _ -> []
    in
    Lwt.map (fun () -> days) (if month = 12 then answer else Lwt.return_unit)
  in
  let action year month day =
    set (year, month, day);
    Lwt.return_unit
  in
  [ Ot.Calendar.make ~init:(2026, 12, 11) ~highlight ~action ()
  ; show_date "date" date
  ]

(* The days of December are only known after a click on the button *)
let calendar_late_page () =
  let answer, wake = Lwt.wait () in
  button "answer" (Lwt.wakeup wake) :: calendar_highlight_page ~answer ()

(* In French. Two months have the same short name, and the week begins on
   Monday. *)
let calendar_french_page () =
  let intl =
    { Ot.Calendar.i_days = ["D"; "L"; "M"; "M"; "J"; "V"; "S"]
    ; i_months =
        [ "Jan"
        ; "Fév"
        ; "Mar"
        ; "Avr"
        ; "Mai"
        ; "Jui"
        ; "Jui"
        ; "Aoû"
        ; "Sep"
        ; "Oct"
        ; "Nov"
        ; "Déc"
        ]
    ; i_start = `Mon
    }
  and button_labels =
    { Ot.Calendar.b_prev_year = "An -"
    ; b_prev_month = "Mois -"
    ; b_next_month = "Mois +"
    ; b_next_year = "An +"
    }
  in
  let calendar, date =
    Ot.Calendar.make_date_picker ~init:(2026, 5, 20) ~intl ~button_labels ()
  in
  [calendar; show_date "date" date]

(* Two of them, because their identifiers must be different *)
let time_picker_page () =
  let picker id =
    let clock, time, _ =
      Ot.Time_picker.make ~init:(10, 30) ~round_5:true ~h24:true ()
    in
    let text (h, m) = Printf.sprintf "%02d:%02d" h m in
    F.div ~a:[F.a_id id] [clock; show (id ^ "-time") (React.S.map text time)]
  in
  [picker "first"; picker "second"]

(* The pages of Ot.Infinite_scroll contain the numbers from 1 to 100, 50px each.
   [infinite_loader] returns the function that loads the [per_call] next ones, and
   the number of its calls. The first [first] ones are already in the page. A call
   fails if the previous one has not ended. *)
let infinite_loader
    ?(wait = fun () -> Js_of_ocaml_lwt.Lwt_js.sleep 0.05)
    ?(per_call = 20)
    ~first
    () =
  let calls, on_call = counter () in
  let last = ref first and loading = ref false in
  let next () =
    let length = min per_call (100 - !last) in
    let numbers = List.init length (fun i -> !last + i + 1) in
    last := !last + length;
    numbers
  in
  let load () =
    on_call ();
    if !loading then failwith "Called before the end of the previous call";
    loading := true;
    Lwt.map next
      (Lwt.finalize wait (fun () ->
           loading := false;
           Lwt.return_unit
       )
      )
  in
  load, calls

let first_numbers first = List.init first succ
let number_attributes = [F.a_class ["number"]; F.a_style "height: 50px"]
let number n = F.div ~a:number_attributes [F.txt (string_of_int n)]
let number_li n = F.li ~a:number_attributes [F.txt (string_of_int n)]

let infinite_make ?a ?spinner ?fail ?wait ?per_call ?(first = 30) () =
  let load, calls = infinite_loader ?wait ?per_call ~first () in
  ( Ot.Infinite_scroll.make ?a ?spinner ?fail
      (List.map number (first_numbers first))
      (fun () -> Lwt.map (List.map number) (load ()))
  , calls )

let infinite_bind ?distance ?(first = 30) () =
  let load, calls = infinite_loader ~first () in
  let container = D.div (List.map number (first_numbers first)) in
  Ot.Infinite_scroll.bind ?distance ~container (fun () ->
      Lwt.map (List.map number) (load ())
  );
  container, calls

let infinite_page ?wait ?per_call ?first () =
  let elt, calls = infinite_make ?wait ?per_call ?first () in
  [show_int "calls" calls; elt]

let infinite_manual_page () =
  let wait, buttons = calls_ended_by_buttons () in
  buttons @ infinite_page ~wait ()

(* The spinner is higher than the screen. The function [retry] is called twice. *)
let infinite_custom_page () =
  let wait, buttons = calls_ended_by_buttons () in
  let spinner () =
    [F.div ~a:[F.a_id "spinner"; F.a_style "height: 700px"] [F.txt "wait"]]
  in
  let fail exn ~retry =
    [ button "retry" (fun () -> retry (); retry ())
    ; F.p ~a:[F.a_id "error"] [F.txt (Printexc.to_string exn)]
    ]
  in
  let elt, calls = infinite_make ~a:[F.a_id "custom"] ~spinner ~fail ~wait () in
  buttons @ [show_int "calls" calls; elt]

(* [append] adds elements to [container] *)
let infinite_raw_page container append =
  let load, calls = infinite_loader ~first:30 () in
  Ot.Infinite_scroll.bind_raw ~container (fun () ->
      Lwt.map (fun numbers -> append numbers; numbers <> []) (load ())
  );
  [show_int "calls" calls; container]

let infinite_ul_page () =
  let ul = D.ul (List.map number_li (first_numbers 30)) in
  infinite_raw_page ul (fun numbers ->
      Manip.appendChildren ul (List.map number_li numbers)
  )

let infinite_reactive_page () =
  let module RList = ReactiveData.RList in
  let data, handle = RList.create (first_numbers 30) in
  infinite_raw_page
    (R.ul (RList.map number_li data))
    (List.iter (fun n -> RList.snoc n handle))

let infinite_scroller ~height content =
  let style = Printf.sprintf "height: %dpx; overflow: auto" height in
  F.div ~a:[F.a_id "scroller"; F.a_style style] [content]

let infinite_scroller_page () =
  let container, calls = infinite_bind ~distance:100 () in
  [show_int "calls" calls; infinite_scroller ~height:300 container]

let infinite_hidden_page () =
  let elt, calls = infinite_make ~first:0 () in
  [ show_int "calls" calls
  ; F.div ~a:[F.a_id "hidden"; F.a_style "display: none"] [elt]
  ]

(* A list in the second page of a carousel. It scrolls with the window, or in the
   page of the carousel if [scroller]. *)
let infinite_carousel_page ~scroller () =
  let elt, calls = infinite_make ~first:0 () in
  let carousel, _, _, state =
    if scroller
    then carousel [page 0 "tomato"; infinite_scroller ~height:150 elt]
    else
      carousel
        ~a:[F.a_class ["full"]]
        ~full_height:`No_header
        [page 0 "tomato"; elt]
  in
  (show_int "calls" calls :: state) @ [(carousel :> Html_types.div_content elt)]

(* The content of the page leaves the document and comes back, as when Eliom keeps
   the pages of the history *)
let infinite_history_page () =
  let wait, buttons = calls_ended_by_buttons () in
  let content = D.div (infinite_page ~wait ()) in
  let container = D.div [content] in
  buttons
  @ [ button "leave" (fun () -> Manip.removeSelf content)
    ; button "back" (fun () -> Manip.appendChild container content)
    ; container
    ]

(* The list is replaced by a new one, to start again from the beginning *)
let infinite_restart_page () =
  let wait, buttons = calls_ended_by_buttons () in
  let elt, calls = infinite_make ~wait () in
  let new_elt, _ = infinite_make ~first:0 () in
  let list = D.div [elt] and new_list = D.div [new_elt] in
  buttons
  @ [ button "replace" (fun () -> Manip.replaceSelf list new_list)
    ; show_int "calls" calls
    ; list
    ]

(* Only the container is replaced, by the one of a complete list *)
let infinite_replace_page () =
  let container, calls = infinite_bind () in
  let new_container, new_calls = infinite_bind ~first:100 () in
  [ button "replace" (fun () -> Manip.replaceSelf container new_container)
  ; show_int "calls" calls
  ; show_int "new_calls" new_calls
  ; F.div [container]
  ]

let show_page () =
  let content =
    match Js.to_string Dom_html.window##.location##.hash with
    | "#autocomplete" -> autocomplete_page ()
    | "#autocomplete-value" ->
        autocomplete_page ~value:{name = "Paris"; country = "FR"} ()
    | "#autocomplete-delay" -> autocomplete_page ~delay:1. ()
    | "#autocomplete-long-delay" -> autocomplete_page ~delay:3600. ()
    | "#autocomplete-manual" -> autocomplete_page ~manual:true ()
    | "#autocomplete-email" -> autocomplete_page ~of_string:email ()
    | "#autocomplete-focus" ->
        autocomplete_page ~of_string:any_city ~on_change:focus_submit ()
    | "#autocomplete-min0" -> autocomplete_page ~min_length:0 ()
    | "#autocomplete-min3" -> autocomplete_page ~min_length:3 ()
    | "#autocomplete-readonly" ->
        autocomplete_page ~min_length:0 ~readonly:true ()
    | "#autocomplete-functions" -> autocomplete_functions_page ()
    | "#autocomplete-popup" -> autocomplete_popup_page ()
    | "#multiple" -> autocomplete_multiple_page ()
    | "#multiple-max" ->
        autocomplete_multiple_page ~max:3 ~remove_label:"Enlever"
          ~value:["Paris"; "Oslo"] ()
    | "#multiple-min0" -> autocomplete_multiple_page ~max:2 ~min_length:0 ()
    | "#multiple-manual" -> autocomplete_multiple_page ~manual:true ()
    | "#multiple-any" ->
        autocomplete_multiple_page ~max:3 ~of_string:any_city
          ~value:["Paris"; "Oslo"] ()
    | "#multiple-readonly" ->
        autocomplete_multiple_page ~max:2 ~readonly:true
          ~value:["Paris"; "Oslo"] ()
    | "#multiple-equal" ->
        autocomplete_multiple_page ~equal:(fun x y -> x.name = y.name) ()
    | "#carousel" -> carousel_page ()
    | "#vertical" -> carousel_page ~vertical:true ()
    | "#arrow-keys" -> arrow_keys_page ()
    | "#arrow-keys-vertical" -> arrow_keys_page ~vertical:true ()
    | "#early" -> early_page ()
    | "#variable" -> variable_page sizes
    | "#variable-position" -> variable_page ~position:2 sizes
    | "#variable-too-far" -> variable_page ~position:10 sizes
    | "#variable-negative" -> variable_page ~position:(-1) sizes
    | "#variable-transform" -> transform_page ()
    | "#variable-lazy" ->
        lazy_page ~page_size:`Variable
          ~make_page_attribute:(fun ~vertical:_ _ ->
            [F.a_style "flex-basis: 40%"]
          )
          "variable"
    | "#variable-synchronized" ->
        synchronized_page ~position:2 ~page_size:`Variable (fun () ->
            variable_pages sizes
        )
    | "#variable-static" -> static_page ~position:2 sizes
    | "#variable-vertical" -> variable_page ~vertical:true [60; 100; 30; 120; 80]
    | "#variable-empty" -> variable_page []
    | "#reactive" -> reactive_page colours ()
    | "#reactive-half" -> reactive_page ~class_:"half" colours ()
    | "#reactive-empty" -> reactive_page [] ()
    | "#reactive-vertical" -> reactive_page ~vertical:true colours ()
    | "#reactive-full-height" ->
        reactive_page ~full_height:`No_header ~class_:"full" ~height:2000
          colours ()
    | "#reactive-variable" ->
        reactive_page ~page_size:`Variable
          ~sizes:
            [ "tomato", 120
            ; "gold", 260
            ; "mediumseagreen", 90
            ; "steelblue", 150
            ; "purple", 70
            ]
          colours ()
    | "#reactive-elements" -> reactive_elements_page ()
    | "#lazy" -> lazy_page "half"
    | "#synchronized" -> synchronized_page (fun () -> List.mapi page colours)
    | "#nested" -> nested_page ()
    | "#raising" -> raising_page ()
    | "#ribbon" -> ribbon_page ()
    | "#ribbon-negative-position" -> ribbon_page ~position:(-1) ()
    | "#created-widgets" -> created_widgets_page ()
    | "#wheel" -> wheel_page 30 ()
    | "#wheel-short" -> wheel_page 3 ()
    | "#wheel-loop" -> wheel_page ~loop:true 30 ()
    | "#wheel-loop-short" -> wheel_page ~loop:true 3 ()
    | "#wheel-faces" -> wheel_page ~faces:20 40 ()
    | "#wheel-overswipe" -> wheel_page ~allow_overswipe:true 30 ()
    | "#drawer-left" -> drawer_page `Left
    | "#drawer-right" -> drawer_page `Right
    | "#drawer-focus" -> drawer_focus_page ()
    | "#drawer-top" -> drawer_page `Top
    | "#drawer-bottom" -> drawer_page `Bottom
    | "#drawer-opened" -> drawer_page ~opened:true `Left
    | "#drawer-locked" -> drawer_page ~wrap_close:(fun _ -> ignore) `Left
    | "#drawer-slow" -> drawer_page ~transition_duration:2. `Left
    | "#buttons" -> buttons_page ()
    | "#dropdown" -> dropdown_page ()
    | "#dropdown-popup" -> dropdown_popup_page ()
    | "#tip" -> tip_page ()
    | "#toggle" -> toggle_page ()
    | "#range" -> range_page ()
    | "#color-picker" -> color_picker_page ()
    | "#picture-uploader" -> picture_uploader_page ()
    | "#picture-uploader-square" -> picture_uploader_page ~ratio:1. ()
    | "#form" -> form_page ()
    | "#popup" -> popup_page ()
    | "#tongue" -> tongue_page ()
    | "#tongue-top" -> tongue_page ~side:`Top ()
    | "#tongue-left" -> tongue_page ~side:`Left ()
    | "#tongue-right" -> tongue_page ~side:`Right ()
    | "#tongue-interval" ->
        tongue_page ~stops:[`Px 70; `Interval (`Px 200, `Px 400)] ()
    | "#panel" -> panel_page ()
    | "#mouse" -> mouse_page ()
    | "#scroll" -> scroll_page ()
    | "#swipe" -> swipe_page ()
    | "#pull" -> pull_page ()
    | "#pull-failing" -> pull_page ~fail:true ()
    | "#pull-header-failing" ->
        pull_page
          ~header:(function None -> [] | Some _ -> failwith "On purpose")
          ()
    | "#time-picker" -> time_picker_page ()
    | "#calendar" -> date_picker ~init:(2026, 12, 20) ()
    | "#calendar-today" -> date_picker ()
    | "#calendar-period" -> calendar_period_page ()
    | "#calendar-plain" -> [Ot.Calendar.make ~init:(2026, 12, 20) ()]
    | "#calendar-1582" -> date_picker ~init:(1582, 11, 20) ()
    | "#calendar-highlight" -> calendar_highlight_page ()
    | "#calendar-late" -> calendar_late_page ()
    | "#calendar-french" -> calendar_french_page ()
    | "#infinite" -> infinite_page ()
    | "#infinite-empty" -> infinite_page ~first:0 ~per_call:5 ()
    | "#infinite-immediate" ->
        infinite_page ~wait:Lwt.return ~first:0 ~per_call:5 ()
    | "#infinite-manual" -> infinite_manual_page ()
    | "#infinite-custom" -> infinite_custom_page ()
    | "#infinite-ul" -> infinite_ul_page ()
    | "#infinite-reactive" -> infinite_reactive_page ()
    | "#infinite-scroller" -> infinite_scroller_page ()
    | "#infinite-hidden" -> infinite_hidden_page ()
    | "#infinite-carousel" -> infinite_carousel_page ~scroller:false ()
    | "#infinite-carousel-scroller" -> infinite_carousel_page ~scroller:true ()
    | "#infinite-history" -> infinite_history_page ()
    | "#infinite-restart" -> infinite_restart_page ()
    | "#infinite-replace" -> infinite_replace_page ()
    | hash -> failwith ("Unknown page " ^ hash)
  in
  Manip.appendChildren (Manip.Elt.body ()) content

let () = Eliom.Client.onload show_page
