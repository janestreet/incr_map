open! Core
open Expect_test_helpers_core
module Which_range = Collate_protocol.Collate_params.Which_range
module Which_range_v1 = Collate_protocol.Collate_params.Stable.Which_range.V1

let diff_key ~from:_ ~to_ = exclave_ Diffable.Optional_diff.return to_
let apply_key _ key_diff = key_diff

let get_diff ~from ~to_ =
  let local_ opt = Which_range_v1.Diff.get diff_key ~from ~to_ in
  if Diffable.Optional_diff.is_none opt
  then None
  else Some (Diffable.Optional_diff.unsafe_value opt)
;;

(* Mapping a diff should be the same as mapping both ends of it:
   [map (apply from diff) = apply (map from) (Diff.map diff)]. *)
let%expect_test "[Diff.map] commutes with [get] and [apply_exn]" =
  let f = String.uppercase in
  let range_gen = Quickcheck_generators.key_range_gen_from_keys ~keys:[ "a"; "b" ] in
  quickcheck
    (Base_quickcheck.Generator.both range_gen range_gen)
    ~sexp_of:[%sexp_of: string Which_range.t * string Which_range.t]
    ~f:(fun (from, to_) ->
      match get_diff ~from ~to_ with
      | None -> ()
      | Some diff ->
        let mapped_diff = Which_range_v1.Diff.map diff ~f_key:f ~f_key_diff:f in
        let expected = Which_range.map ~f to_ in
        (match
           Or_error.try_with (fun () ->
             Which_range_v1.Diff.apply_exn apply_key (Which_range.map ~f from) mapped_diff)
         with
         | Error error ->
           print_cr
             [%message
               "failed to apply mapped diff"
                 (mapped_diff : (string, string) Which_range_v1.Diff.t)
                 (error : Error.t)]
         | Ok actual ->
           require
             ([%equal: string Which_range.t] actual expected)
             ~if_false_then_print_s:
               (lazy
                 [%message
                   "mapped diff produced the wrong range"
                     (mapped_diff : (string, string) Which_range_v1.Diff.t)
                     (actual : string Which_range.t)
                     (expected : string Which_range.t)])));
  [%expect {| |}]
;;
