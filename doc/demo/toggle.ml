open Eliom.Content.Html

let demo () =
  let toggle, on =
    Ot.Toggle.make ~up_txt:"On" ~down_txt:"Off" ~label:"Light" ()
  in
  let state = React.S.map (fun on -> if on then "on" else "off") on in
  [toggle; F.p [F.txt "The light is "; R.txt state; F.txt "."]]
