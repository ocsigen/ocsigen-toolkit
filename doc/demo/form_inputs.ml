open Eliom.Content.Html

let row name input value =
  F.div
    ~a:[F.a_class ["demo-row"]]
    [F.span [F.txt name]; input; F.span [R.txt value]]

(* The name of an input, for screen readers *)
let label name = F.a_aria "label" [name]

let demo () =
  let size, size_value = Ot.Form.int_input ~min:1 ~max:10 3 in
  let size = F.div ~a:[F.a_role ["group"]; label "Size"] [size] in
  let color, (color_value, _) =
    Ot.Form.reactive_select
      ~a:[label "Color"]
      ~options:["red", "Red"; "green", "Green"; "blue", "Blue"]
      ()
  in
  let gift = Ot.Form.reactive_checkbox ~style:`Toggle [F.txt "Gift"] in
  let date, (date_value, _) =
    Ot.Form.reactive_date_input ~a:[label "Date"] ()
  in
  let search, (_, search_value, _) =
    Ot.Form.debounced_input ~a:[label "Search"] ~delay:0.5 ()
  in
  let string_of_size = function Ok n -> string_of_int n | Error () -> "?" in
  let string_of_date = function
    | Some date -> Ot.Form.string_of_date date
    | None -> "no date"
  in
  [ row "Size" size (React.S.map string_of_size size_value)
  ; row "Color" color color_value
  ; row "Option" gift#label (React.S.map string_of_bool gift#value)
  ; row "Date" date (React.S.map string_of_date date_value)
  ; row "Search" search search_value
  ]
