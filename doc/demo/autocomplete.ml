open Eliom.Content.Html
open Lwt.Syntax

let cities =
  String.split_on_char ' '
    "Amsterdam Athens Barcelona Berlin Bordeaux Bristol Brussels Budapest \
     Cambridge Copenhagen Dublin Florence Geneva Hamburg Helsinki Lisbon \
     London Lyon Madrid Marseille Milan Munich Naples Oslo Paris Porto Prague \
     Rome Stockholm Toulouse Vienna Warsaw"

(* In a real application, this is often a request to a server *)
let search text =
  let+ () = Js_of_ocaml_lwt.Lwt_js.sleep 0.3 in
  let prefix = String.lowercase_ascii text in
  List.filter
    (fun city -> String.starts_with ~prefix (String.lowercase_ascii city))
    cities

let demo () =
  let field, _, (city, _) =
    Ot.Autocomplete.make
      ~a_inp:[F.a_placeholder "City"; F.a_aria "label" ["City"]]
      ~to_string:Fun.id search
  in
  let message = function
    | None -> "Where do you live? Try the letter B."
    | Some city -> "You live in " ^ city ^ "."
  in
  [field; F.p [R.txt (React.S.map message city)]]
