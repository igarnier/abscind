let ( let* ) = Result.bind

let invalid_params r = Result.map_error Jsonrpc.Error.invalid_params r

let required name decode method_ params =
  match decode name params with
  | Some value -> Ok value
  | None -> invalid_params (Error (Printf.sprintf "%s is missing %s" method_ name))

let strings_of_json = function
  | `List xs when List.for_all (function `String _ -> true | _ -> false) xs ->
      Ok (List.filter_map (function `String s -> Some s | _ -> None) xs)
  | _ -> Error "expected an array of strings"
