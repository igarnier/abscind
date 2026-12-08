(* The egress proxy, the one program of the image localhost/abscind-proxy
   (sandbox/Containerfile, target proxy). What control gives it (these
   options, the policy file, the CA's files) and reads from it (PROXY_READY,
   the facts on stdout) is numbered in agent/PROXY_PROTOCOL: change the
   number with any of them. *)

open Cmdliner

let () =
  exit (Cmd.eval (Cmd.v (Cmd.info "abscind-proxy" ~version:"0.1.0" ~doc:Proxy_command.doc) (Proxy_command.term ~ready:"PROXY_READY")))
