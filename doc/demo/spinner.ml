open Js_of_ocaml
open Eliom.Content.Html
open Lwt.Syntax

let slow_content () =
  let* () = Js_of_ocaml_lwt.Lwt_js.sleep 2. in
  Lwt.return [F.p [F.txt "Here is the content."]]

let failure () =
  let* () = Js_of_ocaml_lwt.Lwt_js.sleep 2. in
  Lwt.fail_with "no network"

(* The details are for the console, not for the user *)
let show_error exn =
  Console.console##error (Js.string (Printexc.to_string exn));
  [F.p [F.txt "It does not work. Try again later."]]

let demo () =
  let result = D.div [] in
  let load content _ =
    Manip.replaceChildren result
      [Ot.Spinner.with_spinner_no_lwt ~fail:show_error (content ())]
  in
  [ F.button ~a:[F.a_onclick (load slow_content)] [F.txt "Load"]
  ; F.button ~a:[F.a_onclick (load failure)] [F.txt "Load with an error"]
  ; result
  ]
