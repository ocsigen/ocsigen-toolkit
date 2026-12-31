open Eliom.Content.Html
open Lwt.Syntax

let demo () =
  let list = D.ul [D.li [D.txt "Message 1"]] in
  let count = ref 1 in
  (* The result tells whether the refresh succeeded *)
  let refresh () =
    let* () = Js_of_ocaml_lwt.Lwt_js.sleep 1. in
    incr count;
    Manip.insertFirstChild list
      (F.li [F.txt (Printf.sprintf "Message %d" !count)]);
    Lwt.return_true
  in
  let content =
    F.div ~a:[F.a_class ["demo-pull"]] [F.p [F.txt "Pull me down"]; list]
  in
  [Ot.Pulltorefresh.make ~app_only:false ~scale:8. ~content refresh]
