This project uses OxCaml 5.4. This means that your memory about OCaml libraries (even Jane Street ones like Core) is likely to be out of date. Be careful of what you suggest to the user.

The documentation for Core and other JS libraries is not currently available online.

To see the current interfaces, you should directly look at the `.mli` and `_intf.ml` files inside `_opam/lib`.

Some files are hard to navigate because of extensive `ppx_template` usage. There is a hacked-together version of the built documentation, which is available at `~/oxcaml-docs/html`.
