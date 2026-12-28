(lang dune 3.18)

(name ocsigen-toolkit)

(version 5.0.0)

(generate_opam_files true)

(source
 (github ocsigen/ocsigen-toolkit))

(homepage "http://www.ocsigen.org")

(authors "dev@ocsigen.org")

(maintainers "dev@ocsigen.org")

(license "LGPL-2.1-only WITH OCaml-LGPL-linking-exception")

(maintenance_intent "(latest)")

(dialect
 (name "eliom-server")
 (implementation
  (extension "eliom"))
 (interface
  (extension "eliomi")))

(package
 (name ocsigen-toolkit)
 (synopsis
  "Reusable UI components for Eliom applications (client only, or client-server)")
 (description
  "The Ocsigen Toolkit is a set of user interface widgets that facilitate the development of Eliom applications.")
 (depends
  (ocaml
   (>= "4.14"))
  (js_of_ocaml
   (>= "6.5.0"))
  (eliom
   (and
    (>= "13.0.0")
    (< "14.0.0")))
  (calendar
   (>= "2.0.0"))
  lwt_ppx
  (ocsigen-dune-rules
   (= "1.0.0"))
  (ocsigen-ppx-rpc
   (>= "2.0"))
  (ocsipersist-sqlite :with-test)))

(package
 (name ocsigen-toolkit-compat)
 (synopsis "Backward-compatible Ot_xxx module names for ocsigen-toolkit")
 (description
  "Provides the old Ot_xxx module names (e.g. Ot_popup, Ot_carousel) as aliases to the new Ot.Xxx modules. Use this package to ease migration of existing code.")
 (depends
  (ocsigen-toolkit
   (= :version))))
