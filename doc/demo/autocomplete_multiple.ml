open Eliom.Content.Html

let max = 4

let demo () =
  let field, _, (cities, _) =
    Ot.Autocomplete.make_multiple
      ~a_inp:[F.a_placeholder "Add a city"; F.a_aria "label" ["Add a city"]]
      ~max ~value:["Paris"; "Rome"] ~to_string:Fun.id Autocomplete.search
  in
  let message cities =
    Printf.sprintf "%d of %d cities chosen." (List.length cities) max
  in
  [field; F.p [R.txt (React.S.map message cities)]]
