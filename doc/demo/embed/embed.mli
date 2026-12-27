(** Copies the source of the demos into the documentation of the widgets.

    In an interface, a block [{@ocaml file=popup.ml[ ... ]}] shows the demo
    [popup.ml]. Two commands:

    - [embed show DEMOS INTERFACE] prints [INTERFACE], with the current source of
      the demos of directory [DEMOS] in these blocks,
    - [embed rules INTERFACE...] prints the dune rules that compare each
      interface that has such blocks with the result of the first command. *)
