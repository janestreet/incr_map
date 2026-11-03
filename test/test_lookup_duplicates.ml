open Core
open Import

(* Demonstrates ways in which [lookup_entries] might end up having multiple elements. *)

let print_lookup_state lookup =
  print_s ([%sexp_of: (int, string) Incr.Map.Lookup.For_debug.t] lookup)
;;

let make_lookup () =
  let input_map = Incr.Var.create (Int.Map.of_alist_exn [ 0, "v" ]) in
  Incr.Map.Lookup.create (module Int) (Incr.Var.watch input_map) ~data_equal:String.equal
;;

let%expect_test "entries created by same-key finds before a stabilize" =
  let lookup = make_lookup () in
  let _obs = List.init 5 ~f:(fun _ -> Incr.observe (Incr.Map.Lookup.find lookup 0)) in
  Incr.stabilize ();
  print_lookup_state lookup;
  [%expect
    {|
    ((
      (key          0)
      (actual_value v)
      (entries (
        ((saved_value (v)))
        ((saved_value (v)))
        ((saved_value (v)))
        ((saved_value (v)))
        ((saved_value (v)))))))
    |}]
;;

let accumulate_entries_by_toggling lookup n =
  List.init n ~f:(fun _ ->
    let incr = Incr.Map.Lookup.find lookup 0 in
    let obs = Incr.observe incr in
    Incr.stabilize ();
    Incr.Observer.disallow_future_use obs;
    Incr.stabilize ();
    incr)
;;

let%expect_test "toggling necessity accumulates entries for a key" =
  let lookup = make_lookup () in
  let incrs = accumulate_entries_by_toggling lookup 5 in
  let _obs = List.map incrs ~f:Incr.observe in
  Incr.stabilize ();
  print_lookup_state lookup;
  [%expect
    {|
    ((
      (key          0)
      (actual_value v)
      (entries (
        ((saved_value (v)))
        ((saved_value (v)))
        ((saved_value (v)))
        ((saved_value (v)))
        ((saved_value (v)))))))
    |}]
;;
