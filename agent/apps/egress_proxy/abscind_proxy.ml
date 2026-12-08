(* The egress proxy, the one program of the image localhost/abscind-proxy
   (sandbox/Containerfile, target proxy). What control gives it (these
   options, the policy file, the CA's files) and reads from it (PROXY_READY,
   the facts on stdout) is numbered in agent/PROXY_PROTOCOL: increase the
   number in a commit that changes one of them incompatibly. A field added
   to the policy is not such a change (Egress_policy has its own version, and
   reads a newer one as far as it knows). *)

open Cmdliner

let () =
  exit (Cmd.eval (Cmd.v (Cmd.info "abscind-proxy" ~version:"0.1.0" ~doc:Proxy_command.doc) (Proxy_command.term ~ready:"PROXY_READY")))
