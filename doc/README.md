# How the Ocsigen Toolkit documentation is generated

The Ocsigen Toolkit documentation published at
<https://ocsigen.org/ocsigen-toolkit/> is built with **odoc** and themed with the
Ocsigen site chrome by [**wodoc**](https://github.com/ocsigen/wodoc) (an odoc
driver). The same odoc sources are also what ocaml.org renders.

Ocsigen Toolkit is a **client/server** project: it ships its server and client
APIs as two libraries of the same package (`ocsigen-toolkit.server` /
`ocsigen-toolkit.client`) with the **same module names**, so `dune build @doc`
collides. The API is therefore built with `odoc_driver ocsigen-toolkit --remap`
(the engine ocaml.org uses) on the **installed** package — i.e. the documented
version is whatever the build switch has installed.

## Sources

| What | Where | Format |
|---|---|---|
| Manual | the package's `(documentation)` `.mld` (`doc/*.mld`) | odoc pages |
| Manual nav | the static `(nav …)` in [`doc/wodoc`](wodoc) | wodoc config |
| Live demos | the program in [`doc/demo`](demo) | client-side OCaml |
| Server / client API | the installed `ocsigen-toolkit.server` / `.client` libraries | odoc comments |
| Site configuration | [`doc/wodoc`](wodoc) | wodoc config (S-expression) |

The whole site — per-side API navs, the client/server switch, the body colour,
the shared manual nav, and the rewriting of sibling Ocsigen projects' cross-refs
to relative links — is declared in [`doc/wodoc`](wodoc) and produced by a single
`wodoc build`. There is **no `build.sh`** and no Python.

## Build

`wodoc build` documents the **installed** `ocsigen-toolkit`, so install it first
(from the ref you want to document) in a switch that also has `wodoc`:

```
opam install .                       # the version to document
opam install wodoc                   # the odoc driver / theming
wodoc build --config doc/wodoc --label dev --out _doc-site/dev \
  --menu https://ocsigen.org/doc/menu.html
```

`wodoc build` runs `odoc_driver ocsigen-toolkit --remap` on the installed
package, assembles every page into the Ocsigen site and writes the version
redirect. Add `--local` to fetch the shared `/css//img/` assets and preview offline.

> **Toolchain (CI).** The cross-library link fix lives in the
> [balat/odoc](https://github.com/balat/odoc) fork, which wodoc pulls in through
> its opam `pin-depends`. Do **not** pin `odoc` yourself — that conflicts with
> wodoc's pin. `wasm_of_ocaml-compiler` (a client-toolchain dep) needs a recent
> binaryen, installed by the `Set up Binaryen` CI step.

## Live demos

The documentation of the widgets, in their interfaces, shows them in frames. All the
frames load the same client-side program, [`doc/demo`](demo): the fragment of the URL
selects the demo (`demo/index.html#popup`), and without it the page lists them.
`wodoc build` compiles the program (`dune build @doc-manual`) and publishes it in
`demo/`, so each version of the documentation keeps its own demos.

The home page ([`index.mld`](index.mld)) shows a small sample of them. If you change
the height of one of these frames, change it there too.

To try them, serve the directory over HTTP (they do not work from `file://`):

```
dune build --profile release @doc-manual
ocsigenserver --serve _build/default/doc/demo/site
```

To add a demo:

1. Write `doc/demo/<widget>.ml`, with a function `demo`, and add it to the list in
   `doc/demo/demo.ml`. If the demo needs some style, write `doc/demo/<widget>.css`.
   A widget can have several demos (`carousel_tabs.ml`): all the style sheets are
   loaded together, so start their selectors with a class of the demo, or of the widget
   if it has only one demo.
   If the widget only follows a finger, `Finger.of_mouse` lets the reader try it with a
   mouse (`Ot.Swipe` has a parameter for that).
2. In the interface of the widget, add the frame, the links to the demo and to its
   style sheet, and an empty block `{@ocaml file=<widget>.ml[` ... `]}`, like in
   [`toggle.eliomi`](../src/widgets/Ot/toggle.eliomi).
3. Run `dune test`, then `dune promote`: they copy the code of the demo into the block,
   with the program [`doc/demo/embed`](demo/embed). Do it again after each change of the
   demo.

The frame is a wodoc directive. wodoc cannot rewrite the interfaces before odoc reads
them, so it is written as an HTML comment, `{%html:<!--wodoc:iframe …-->%}`, and not as
`{%wodoc:iframe …%}`. On ocaml.org, the frame is not displayed: the link to the demo
replaces it.

`wodoc build` takes the interfaces from the installed package, but the demos from the
working tree: after a change in a demo, run `opam install .` again, or the page shows
the old code.

The links "Open the demo in its own page" go to the `dev` documentation, in all the
versions: `latest` has no demos yet. They can use `latest` after the next release.

## Deployment (CI)

[`.github/workflows/doc.yml`](../.github/workflows/doc.yml) builds and publishes to
the project's **`gh-pages`** branch (served at `ocsigen.org/ocsigen-toolkit/`). The
CI triggers **only on `master`**, so pushing any other branch never deploys:

- **push to `master`** → rebuilds and deploys the **`dev`** docs only.

Stable versions are **not** built by CI on push: they are published by the
`release` job (below). Each CI run replaces only the `dev/` directory; the other
version directories already on `gh-pages` are preserved.

## Releasing a stable version

The CI builds only `dev/`. To publish a stable version, trigger the
**Documentation** workflow's `release` job with the **version** input — either:

- **CLI** (from a clone of the repo): `gh workflow run doc.yml -f version=1.2.3`
- **GitHub UI**: repo → *Actions* → *Documentation* (left sidebar) → *Run workflow*
  (top-right) → set **version** (e.g. `1.2.3`) → *Run workflow*.

The `release` job freezes the current `dev/` docs as `/<version>/`, repoints the
`latest` symlink, writes the root redirect and refreshes `versions.json` — via
`wodoc release --from dev --version <version>`. No rebuild: the docs of a release
are exactly the `dev` docs at that point.

Equivalently, by hand on a `gh-pages` checkout:

```
wodoc release --site . --from dev --version <version>
git add -A && git commit -m "Release doc <version>" && git push
```
