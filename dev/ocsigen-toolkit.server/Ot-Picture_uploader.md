# Module `Ot.Picture_uploader`

### Picture uploader widget

`Picture_uploader` allows the user to see a picture before sending it to the server. Also, controllers can be added to allow the user to specify a cropping area, with a mouse, a finger or the keyboard. No cropping is actually done on the client side, it MUST be handled on server side: the function that sends the file receives the whole file, and the part to remove on each side, in percent. If the browser cannot display the file, the cropping area is hidden, and there is nothing to remove, even with a ratio.

[Live demo of Ot.Picture_uploader](../../../demo/index.html#picture-uploader)

[Open the demo in its own page](https://ocsigen.org/ocsigen-toolkit/dev/demo/#picture-uploader), or see [its style sheet](https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/picture_uploader.css).

This demo uses [`mk_form`](./#val-mk_form). It does not send anything: it shows what an application would send. To send the file to an Eliom service, use the functions `mk_service` and `ocaml_service_upload`. `~crop:(Some 1.)` asks for a square: at the start, the largest one, in the middle of the picture.

With the keyboard, Tab goes to the cropping area, then to its four edges, if there is a picture. The arrows move them by one percent of the picture, or by ten percent with Shift. On an edge, Page Up and Page Down also move by ten percent, and Home and End go as far as possible.

```ocaml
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
```
`ot_picture_uploader.css` is required. The demo changes the size of the picture and the look of the first button.

```ocaml
type cropping = (float * float * float * float) React.S.t
```
```ocaml
type 'a upload =
  ?progress:(int -> int -> unit) ->
  ?cropping:cropping ->
  Js_of_ocaml.File.file Js_of_ocaml.Js.t ->
  'a Lwt.t
```
```ocaml
type ('a, 'b) service =
  (unit,
    'a * ((float * float * float * float) option * Eliom.Lib.file_info),
    Eliom.Service.post,
    Eliom.Service.non_att,
    Eliom.Service.co,
    Eliom.Service.non_ext,
    Eliom.Service.reg,
    [ `WithoutSuffix ],
    unit,
    [ `One of 'a Eliom.Parameter.ocaml ] Eliom.Parameter.param_name
    * ([ `One of (float * float * float * float) option Eliom.Parameter.ocaml ]
         Eliom.Parameter.param_name
       * [ `One of Eliom.Lib.file_info ] Eliom.Parameter.param_name),
    'b Eliom.Service.ocaml)
    Eliom.Service.t
```
a service that implements a function with type `'a -> 'b`

```ocaml
type crop_names = {
  n_area : string;
  n_top : string;
  n_right : string;
  n_bottom : string;
  n_left : string;
}
```
The names of the cropping area and of its four edges, for screen readers. The defaults are `"Crop area"`, `"Top edge"`, `"Right edge"`, `"Bottom edge"` and `"Left edge"`.

```ocaml
val input : 
  ?a:[< Html_types.label_attrib Class ] Eliom.Content.Html.attrib list ->
  [< Html_types.label_content_fun ] Eliom.Content.Html.elt list ->
  [> `Input ] Eliom.Content.Html.elt * [> `Label ] Eliom.Content.Html.elt
```
Create a file input element with good input type `ot-pup-input` class and wrap it into a label. Return (input node, label node)

```ocaml
val preview : 
  ?a:[< Html_types.img_attrib Class ] Eliom.Content.Html.attrib list ->
  unit ->
  [> `Img ] Eliom.Content.Html.elt
```
Create a img element with no src, no alt and `ot-pup-preview` class.

```ocaml
val submit : 
  ?a:[< Html_types.button_attrib Class ] Eliom.Content.Html.attrib list ->
  [< Html_types.button_content ] Eliom.Content.Html.elt list ->
  [> `Button ] Eliom.Content.Html.elt
```
Create a button with `ot-pup-sumit` clas

```ocaml
val mk_form : 
  ?after_submit:(unit -> unit Lwt.t) ->
  ?crop:float option ->
  ?crop_names:crop_names ->
  ?input:
    ([< Html_types.label_attrib Class ] Eliom.Content.Html.attrib list
     * [< Html_types.label_content_fun ] Eliom.Content.Html.elt list) ->
  ?submit:
    ([< Html_types.button_attrib Class ] Eliom.Content.Html.attrib list
     * [< Html_types.button_content_fun ] Eliom.Content.Html.elt list) ->
  unit upload ->
  [> `Form ] Eliom.Content.Html.elt Lwt.t
```
Ready-to-use form. Customizable with `input`, the input button content, `submit`, the submit button content. If `crop` is present, cropping is enable, with the optional ratio it is. `crop_names` are the names of the cropping area and of its edges, for screen readers. The last argument determines the method by which the file is uploaded.

```ocaml
val mk_service : string -> 'a Deriving_Json.t -> ('a, 'b) service
```
`mk_service name arg_deriver` Create a named service taking `(arg_deriver, (cropping, file))` parameter
