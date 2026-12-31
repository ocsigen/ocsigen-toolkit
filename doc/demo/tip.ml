open Js_of_ocaml
open Eliom.Content.Html

let show_tip origin =
  ignore
    (Ot.Tip.display
       ~container_a:[F.a_class ["ot-tip-menu"; "demo-tip"]]
       ~origin
       ~content:(fun _close -> [F.div [F.txt "Click anywhere to close me."]])
       ()
    )

let demo () =
  let help =
    F.button
      ~a:
        [ F.a_aria "label" ["Help"]
        ; F.a_onclick (fun ev -> Js.Opt.iter ev##.currentTarget show_tip)
        ]
      [F.txt "?"]
  in
  [F.p [F.txt "Do you need some help? "; help]]
