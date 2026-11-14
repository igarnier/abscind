(lang dune 3.24)
(name acp_toy)
(generate_opam_files true)

(package
 (name acp_toy)
 (allow_empty)
 (synopsis "A from-scratch ACP sandbox agent and Claude Code adapter")
 (depends
  (ocaml (>= 5.2))
  dune
  yojson
  eio
  eio_main
  cohttp-eio
  cmdliner
  logs
  fmt
  alcotest))
