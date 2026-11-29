; Per-package odoc configuration (read by odoc_driver, both on ocaml.org and
; by wodoc). Declares the packages and libraries whose modules and pages the
; manual references with the {!/package-or-library/...} path syntax, whether
; they are dependencies or not. Those that depend on this package are in
; x-extra-doc-deps (opam template) rather than in depends, which would make a
; cycle.
; react and tyxml.functor: the libraries of Ocsigen Toolkit use them only
; through other libraries, so without them, types such as [React.S.t] or
; [Html_types.div] in the API are not links on ocaml.org.
(libraries eliom.server react tyxml.functor)
(packages eliom ocsigen-start ocsigen)
