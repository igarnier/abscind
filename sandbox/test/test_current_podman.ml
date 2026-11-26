(* current_podman's index decision (B3): what `podman manifest inspect`
   said of each repository digest, classified, then chosen. An unsure
   answer is never "no index": that would announce a base as moved when
   the registry only did not answer. *)

open Current_podman.Index

let own = "sha256:" ^ String.make 64 'a'
let index_json listed = Printf.sprintf {|{"schemaVersion":2,"manifests":[{"digest":"%s"}]}|} listed

let name = function
  | Index_listing -> "listing"
  | Index_other -> "other"
  | Single -> "single"
  | Failed _ -> "failed"

let test_classify () =
  let c ~status ?(stdout = "") ?(stderr = "") () = name (classify ~own ~status ~stdout ~stderr) in
  let check what expected got = Alcotest.(check string) what expected got in
  check "an index listing the image" "listing" (c ~status:0 ~stdout:(index_json own) ());
  check "an index listing another" "other" (c ~status:0 ~stdout:(index_json ("sha256:" ^ String.make 64 'b')) ());
  check "refused as a single image" "single"
    (c ~status:125
       ~stderr:{|Error: parsing manifest blob "{...}" as a "application/vnd.oci.image.manifest.v1+json": Treating single images as manifest lists is not implemented|}
       ());
  check "the registry unreachable" "failed"
    (c ~status:125 ~stderr:"Error: reading image: pinging container registry: dial tcp: lookup registry-1.docker.io: no such host" ());
  check "an unknown failure" "failed" (c ~status:1 ~stderr:"something else" ());
  check "succeeded, not JSON" "failed" (c ~status:0 ~stdout:"nope" ());
  check "succeeded, a single manifest's JSON" "failed" (c ~status:0 ~stdout:{|{"schemaVersion":2,"config":{}}|} ())

let test_choose () =
  let show = function
    | Ok (`Index (d, others)) -> "index " ^ d ^ " +" ^ String.concat "," others
    | Ok `No_index -> "no index"
    | Error e -> "error " ^ e
  in
  let check what expected l = Alcotest.(check string) what expected (show (choose l)) in
  check "the index" "index i +" [ ("s", Single); ("i", Index_listing) ];
  check "two indexes listing it" "index i1 +i2" [ ("i1", Index_listing); ("i2", Index_listing) ];
  check "an index found despite a failure" "index i +" [ ("x", Failed "down"); ("i", Index_listing) ];
  check "only single images: no index" "no index" [ ("s1", Single); ("s2", Single) ];
  check "an index not listing it, singles: no index" "no index" [ ("o", Index_other); ("s", Single) ];
  check "none at all: no index" "no index" [];
  check "a failure and no index: an error, not a fallback" "error down" [ ("s", Single); ("x", Failed "down") ];
  check "all failed: an error" "error a" [ ("x", Failed "a"); ("y", Failed "b") ]

let () =
  Alcotest.run "current_podman"
    [ ("index", [ Alcotest.test_case "classify" `Quick test_classify; Alcotest.test_case "choose" `Quick test_choose ]) ]
