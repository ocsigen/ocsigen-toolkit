open Js_of_ocaml
open Eliom.Content.Html
open Lwt.Syntax

(* An application would send to its server the file and the part to remove on each
   side, in percent *)
let upload result ?progress:_ ?cropping file =
  let top, right, bottom, left =
    match cropping with
    | Some cropping -> React.S.value cropping
    | None -> 0., 0., 0., 0.
  in
  Manip.replaceChildren result
    [ F.txt
        (Printf.sprintf
           "%s: %d bytes. Remove %.0f%% (top), %.0f%% (right), %.0f%% \
            (bottom), %.0f%% (left)."
           (Js.to_string file##.name)
           file##.size top right bottom left
        )
    ];
  Lwt.return_unit

let demo () =
  let result = D.p [D.txt "The picture stays in your browser."] in
  let form =
    let* form =
      Ot.Picture_uploader.mk_form ~crop:(Some 1.)
        ~input:([], [F.txt "Choose a picture"])
        ~submit:([], [F.txt "Send"])
        (upload result)
    in
    Lwt.return [form]
  in
  [Ot.Spinner.with_spinner_no_lwt ~a:[F.a_class ["demo-picture"]] form; result]
