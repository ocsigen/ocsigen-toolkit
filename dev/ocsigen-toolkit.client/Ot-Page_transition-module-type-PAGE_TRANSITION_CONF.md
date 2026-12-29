# Module type `Page_transition.PAGE_TRANSITION_CONF`

Suppose that screenshots are stored in objects of type `screenshot`. Users need to provide a module which specifies the type screenshot (e.g. string) and a function `screenshot_container` that creates a html element from the screenshot. This element must have DOM semantics (module `Eliom.Content.Html.D`): the widget changes its classes.

```ocaml
type screenshot
```
```ocaml
val screenshot_container : 
  screenshot option ->
  Html_types.div_content Eliom.Content.Html.elt
```
