(** Server-Sent Events framing. *)

let event ?id ?event data =
  let has chars s = String.exists (fun c -> String.contains chars c) s in
  if has "\r" data || has "\r\n" (Option.value event ~default:"") then invalid_arg "Sse.event: a line break";
  let buffer = Buffer.create 256 in
  (match id with
  | Some id -> Buffer.add_string buffer (Printf.sprintf "id: %d\n" id)
  | None -> ());
  (match event with
  | Some name -> Buffer.add_string buffer (Printf.sprintf "event: %s\n" name)
  | None -> ());
  String.split_on_char '\n' data
  |> List.iter (fun line ->
         Buffer.add_string buffer "data: ";
         Buffer.add_string buffer line;
         Buffer.add_char buffer '\n');
  Buffer.add_char buffer '\n';
  Buffer.contents buffer

let keepalive = ": keep-alive\n\n"

let content_type = "text/event-stream"
