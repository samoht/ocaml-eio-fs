(lang dune 3.21)

(using mdx 0.4)

(cram enable)

(name eio-fs)

(generate_opam_files true)
(implicit_transitive_deps false)

(license ISC)
(authors "Thomas Gazagnaire <thomas@gazagnaire.org>" "Thomas Leonard" "Patrick Ferris")
(maintainers "Thomas Gazagnaire <thomas@gazagnaire.org>")

(source (github samoht/ocaml-eio-fs))

(package
 (name eio-fs)
 (synopsis "Filesystem helpers and an in-memory backend for Eio")
 (tags (eio filesystem in-memory chaos))
 (description
  "Helpers for standard [Eio.Path] values and an in-memory filesystem backend.
   [Eio_fs.Fs.v ()] creates a fresh filesystem, [Eio_fs.Fs.load] populates it
   from an existing directory tree, and [Eio_fs.Fs.tree] renders a filesystem
   tree. The [eio-fs-crunch] binary embeds a directory tree as an OCaml
   module that rebuilds it in memory at runtime, in the style of ocaml-crunch.
   Adapted from Patrick Ferris's eio_mem
   (https://tangled.org/patrick.sirref.org/eio_mem), which is itself derived
   from the Eio filesystem interfaces.")
 (depends
  (hermetic (>= 0.1.0))
  (ocaml (>= 5.4))
  (eio (>= 1.7))
  fmt
  (cstruct (>= 6.2.0))
  (optint (>= 0.3.1))
  (console (>= 0.10.1))
  (cmdliner (>= 1.1.0))
  (eio_main (>= 1.7))
  (conf-linux-libc-dev (= :os linux))
  (mdx (and :with-test (>= 2.3.0)))
  (alcotest (and :with-test (>= 1.7.0)))
  (alcobar :with-test)
  (mtime (and :with-test (>= 2.0.0)))))
