[%%shared.start]

(** {2 Pull to refresh}

    This widget can handle any element that needs to be refreshed after being
    pulled down with a finger, from the top of the page.

    It needs a touch screen. On a computer, in this demo only, the mouse acts as
    the finger.

    {%html:<!--wodoc:iframe src="../../../demo/index.html#pulltorefresh" title="Live demo of Ot.Pulltorefresh" width=375 height=280 loading=lazy-->%}

    {{:https://ocsigen.org/ocsigen-toolkit/dev/demo/#pulltorefresh}Open the demo in its own page},
    or see {{:https://github.com/ocsigen/ocsigen-toolkit/blob/master/doc/demo/pulltorefresh.css}its
    style sheet}.

    The function given to the widget refreshes the content, and returns whether
    it worked. By default the gesture is active only in a mobile application:
    [~app_only:false] adds it to the Web page too. [~scale:8.] makes the gesture
    shorter: about 100 pixels, instead of 256 by default.

    {@ocaml file=pulltorefresh.ml[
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
    ]}

    [ot_pull_to_refresh.css] is required, with [ot_icons.css] and
    [ot_spinner.css] for the default spinner. It expects
    [box-sizing: border-box] on the elements with class
    [ot-pull-refresh-head-container]: the demo adds it. *)

(** Represents the state of the gesture behavior.
 `Pulling` happens while the motion hasn't reached the threshold.
 `Ready` happens while releasing the fingers will trigger the event.
 `Succeeded` happens for a short time after a sucessfull event.
 `Failed` happens for a short time after a failed event.
 *)
type state = Pulling | Ready | Loading | Succeeded | Failed

val make :
     ?a:[< Html_types.div_attrib > `Class] Eliom.Content.Html.attrib list
  -> ?app_only:bool
  -> ?scale:float
  -> ?dragThreshold:float
  -> ?refresh_timeout:float
  -> ?header:
       (state option -> Html_types.div_content Eliom.Content.Html.elt list)
       Eliom.Shared.Value.t
  -> content:Html_types.div_content Eliom.Content.Html.elt
  -> (unit -> bool Lwt.t) Eliom.Client_value.t
  -> [> `Div] Eliom.Content.Html.elt
(**
   Creates a pull-to-refresh container from an html element.
   [?a] is the attribute array of the returned element
   [?app_only] specifies whether to activate the behavior only in the mobile app
   or also do it in a browser. Useful if you want refreshable contents
   in your page that should also work inside a mobile browser.
   (default true)
   [?scale] is the scaling factor of the drag motion.
   Higher values means the page will follow the motion of the finger
   more closely.
   (default 5)
   [?dragThreshold] is a threshold. The container will be refreshed if the
   motion distance goes above the specified threshold
   (default 80px).
   [?refresh_timeout] is the maximum amount of seconds
   to wait for the reload to happen.
   If there is a connection error or some other error,
   this duration is how long to wait for a response.
   Then the refresh is cancelled, with [Lwt.cancel]. If it cannot be
   cancelled, it goes on, and another one can start in the meantime.
   (default 20s)
   [?header] is a function defining what to display in
   the space revealed when pulling the page down, depending on the state of
   the gesture.
   IMPORTANT NOTE: Because of the way this module is implemented,
   that space needs a fixed height.
   If you want to give a custom display function, you also need to
   re-style the class `ot-pull-refresh-head-container`
   to override its height and top-margin.
   (default displays a spinner until success or failure)
   [content] is the html element from which the container is created.
   Finally, user needs to provide an [afterPull] function to refresh the
   container. It returns whether the refresh succeeded. An exception is a
   failure too.
*)
