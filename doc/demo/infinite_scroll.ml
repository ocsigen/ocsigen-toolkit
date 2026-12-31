open Eliom.Content.Html
open Lwt.Syntax

let total = 100
let step = 20

let demo () =
  let loaded = ref 0 in
  let load () =
    if !loaded >= total
    then Lwt.return_nil
    else
      (* In a real application, this is a request to a server *)
      let+ () = Js_of_ocaml_lwt.Lwt_js.sleep 0.7 in
      let first = !loaded + 1 in
      loaded := !loaded + step;
      List.init step (fun i ->
          F.p [F.txt (Printf.sprintf "Message %d" (first + i))]
      )
  in
  [Ot.Infinite_scroll.make [] load]
