(* agent/PROTOCOL at a commit: the interface number the agent image is
   labelled with (abscind.protocol), which control compares with its own.
   An Error, not an empty label, when it cannot be read or is not a number:
   an image labelled "" would replace a working latest and be refused by
   control (B4). *)

(* What [git show COMMIT:agent/PROTOCOL] gave: its exit status and output. *)
let of_git_show status text =
  match status with
  | Unix.WEXITED 0 ->
      let p = String.trim text in
      (* Integers separated by single dots ("1", "1.2"): the form of
         agent/PROTOCOL, which control compares the label with. *)
      let number n = n <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) n in
      if String.length p <= 16 && List.for_all number (String.split_on_char '.' p) then Ok p
      else Error (Printf.sprintf "agent/PROTOCOL is not an interface number: %S" p)
  | Unix.WEXITED n -> Error (Printf.sprintf "git show agent/PROTOCOL: exit %d" n)
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> Error (Printf.sprintf "git show agent/PROTOCOL: signal %d" n)

let at ~repo hash =
  let ic =
    Unix.open_process_args_in "git" [| "git"; "-C"; repo; "show"; hash ^ ":agent/PROTOCOL" |]
  in
  let text = In_channel.input_all ic in
  of_git_show (Unix.close_process_in ic) text
