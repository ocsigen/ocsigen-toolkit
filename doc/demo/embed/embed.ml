let read file = In_channel.with_open_bin file In_channel.input_all
let lines_of_file file = String.split_on_char '\n' (read file)

(* The indentation and the file of a line {@ocaml file=popup.ml[ *)
let demo_of_line line =
  match Scanf.sscanf line "%[ ]{@ocaml file=%[^[ ][%!" (fun i f -> i, f) with
  | demo -> Some demo
  | exception (Scanf.Scan_failure _ | End_of_file) -> None

let source directory indentation file =
  let source = String.trim (read (Filename.concat directory file)) in
  List.map
    (fun line -> if line = "" then line else indentation ^ line)
    (String.split_on_char '\n' source)

let show directory interface =
  let rec copy = function
    | [] -> []
    | line :: rest -> (
      match demo_of_line line with
      | None -> line :: copy rest
      | Some (indentation, file) ->
          (line :: source directory indentation file)
          @ copy (skip file (indentation ^ "]}") rest)
    )
  and skip file closing = function
    | [] -> failwith (Printf.sprintf "%s: no end after %s" interface file)
    | line :: _ as rest when line = closing -> rest
    | _ :: rest -> skip file closing rest
  in
  print_string (String.concat "\n" (copy (lines_of_file interface)))

(* Dune also gives its preprocessed copies of the interfaces, popup.pp.eliomi *)
let is_source interface =
  let name = Filename.remove_extension (Filename.basename interface) in
  not (String.contains name '.')

let has_demo interface =
  List.exists (fun line -> demo_of_line line <> None) (lines_of_file interface)

(* The rules are for a subdirectory of the one of the paths *)
let print_rules interface =
  let name = Filename.basename interface in
  Printf.printf
    {|(rule
 (deps
  (glob_files %%{project_root}/doc/demo/*.ml))
 (action
  (with-stdout-to
   %s
   (run ../embed.exe show %%{project_root}/doc/demo %%{dep:../%s}))))

(rule
 (alias runtest)
 (action
  (diff ../%s %s)))
|}
    name interface interface name

let () =
  match Array.to_list Sys.argv with
  | [_; "show"; directory; interface] -> (
    try show directory interface
    with Failure message -> prerr_endline message; exit 1
  )
  | _ :: "rules" :: interfaces ->
      interfaces
      |> List.filter (fun interface -> is_source interface && has_demo interface)
      |> List.iter print_rules
  | _ ->
      prerr_endline "Usage: embed (show DEMOS INTERFACE | rules INTERFACE...)";
      exit 2
