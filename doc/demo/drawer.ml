open Eliom.Content.Html

let demo () =
  let page, go_to = React.S.create "Home" in
  let menu = D.ul ~a:[D.a_class ["demo-drawer-menu"]] [] in
  let drawer, open_drawer, close_drawer = Ot.Drawer.drawer [menu] in
  let item name =
    let choose _ = go_to name; close_drawer () in
    F.li [F.button ~a:[F.a_onclick choose] [F.txt name]]
  in
  Manip.appendChildren menu [item "Home"; item "Messages"; item "Settings"];
  [ drawer
  ; F.div
      ~a:[F.a_class ["demo-drawer-page"]]
      [ F.p [F.txt "Page: "; R.txt page]
      ; F.button
          ~a:[F.a_onclick (fun _ -> open_drawer ())]
          [F.txt "Open the menu"]
      ]
  ]
