open Js_of_ocaml
open Eliom.Content.Html
open Lwt.Syntax

(* A line that goes away when you swipe it far enough to the left, or fast *)
let line name =
  let line = D.div ~a:[D.a_class ["demo-line"]] [D.txt name] in
  let width () = float (To_dom.of_element line)##.offsetWidth in
  let compute_final_pos ~velocity pos =
    (* Where the line would be 0.2 seconds later at this speed *)
    let target = pos +. (0.2 *. velocity) in
    if target < -.width () /. 3. then -.width () else 0.
  in
  (* The user can still catch the line while it goes away *)
  let leaving = ref false in
  let onstart _ = leaving := false in
  let onend final_pos =
    leaving := final_pos < 0.;
    if !leaving
    then
      Lwt.async (fun () ->
          let+ () = Js_of_ocaml_lwt.Lwt_js.sleep 0.3 in
          if !leaving then Manip.removeSelf line
      )
  in
  let _move_to =
    Ot.Swipe.bind ~mouse:true ~transition_duration:0.3
      ~min:(fun () -> -.width ())
      ~max:(fun () -> 0.)
      ~compute_final_pos ~onstart ~onend line
  in
  line

let demo () =
  let list = D.div ~a:[D.a_class ["demo-lines"]] [] in
  let fill _ =
    Manip.replaceChildren list (List.map line ["Flour"; "Eggs"; "Milk"; "Salt"])
  in
  fill ();
  [list; F.button ~a:[F.a_onclick fill] [F.txt "Fill the list again"]]
