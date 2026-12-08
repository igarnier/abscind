let member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let string_member key json =
  match member key json with Some (`String s) -> Some s | _ -> None

let int_member key json =
  match member key json with
  | Some (`Int n) -> Some n
  | Some (`Intlit s) -> int_of_string_opt s
  | _ -> None

let bool_member key json =
  match member key json with Some (`Bool b) -> Some b | _ -> None

let list_member key json =
  match member key json with Some (`List xs) -> Some xs | _ -> None

let assoc_member key json =
  match member key json with Some (`Assoc _ as a) -> Some a | _ -> None
