open Eliom.Content.Html

let demo () =
  let choice, choose = React.S.create "nothing yet" in
  let item name =
    F.button ~a:[F.a_onclick (fun _ -> choose name)] [F.txt name]
  in
  [ F.p [F.txt "You chose: "; R.txt choice; F.txt "."]
  ; Ot.Buttons.dropdown
      ~a:[F.a_class ["demo-menu"]]
      ~menu:[item "Open"; item "Rename"; item "Delete"]
      [F.txt "File"]
  ]
