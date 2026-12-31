open Eliom.Content.Html

let css_color (hue, saturation, value) =
  let red, green, blue = Ot.Color_picker.hsv_to_rgb hue saturation value in
  Printf.sprintf "rgb(%.0f, %.0f, %.0f)" red green blue

let demo () =
  let picker, color = Ot.Color_picker.make ~hsv:(210, 0.8, 0.8) () in
  let color = React.S.map css_color color in
  [ picker
  ; F.p
      [ F.span
          ~a:
            [ F.a_class ["demo-color"]
            ; R.a_style (React.S.map (( ^ ) "background-color: ") color)
            ]
          []
      ; R.txt color
      ]
  ]
