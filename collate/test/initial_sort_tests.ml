open! Core
open Expect_test_helpers_core
module Test = Incr_map_collate_test
module Filter = Test.Filter
module Order = Test.Order

(* Tests of [?initial_sort]: a caller-provided implementation of the from-scratch sort
   inside [Incr_map_collate.collate]. *)

let do_collate ~initial_sort ?operation_order input collate =
  Incr_map_collate.collate
    ~initial_sort
    ~filter:
      (Incr_map_collate.Filter.by_predicate
         ?operation_order
         ~filter_equal:Filter.equal
         ~filter_to_predicate:Filter.to_predicate
         ())
    ~order_to_compare:Order.to_compare
    ~order_equal:Order.equal
    input
    collate
;;

let script t =
  Test.print_res t;
  Test.modify_map_and_stabilize t ~f:(fun map -> Map.set map ~key:"MSFT" ~data:(5, 0.5));
  Test.print_res t;
  Test.set_collate t ~filter:Filter.Key_has_vowel;
  Test.print_res t;
  Test.set_collate t ~order:Order.By_price;
  Test.print_res t;
  Test.set_collate t ~order:Order.By_price_and_key;
  Test.print_res t;
  Test.modify_map_and_stabilize t ~f:(fun map -> Map.remove map "VOD");
  Test.print_res t
;;

let%expect_test "a collation whose [initial_sort] sorts correctly collates identically \
                 to the default, across data, filter and order changes"
  =
  script (Test.init_test ~order:Order.By_price_and_key ());
  let default_output = [%expect.output] in
  let initial_sort _order ~compare arr = Array.sort arr ~compare in
  script
    (Test.init_test
       ~do_collate:(do_collate ~initial_sort)
       ~order:Order.By_price_and_key
       ());
  let hooked_output = [%expect.output] in
  require_equal (module String) default_output hooked_output;
  print_string hooked_output;
  [%expect
    {|
    (((AAPL (10 1))
      (VOD  (10 2))
      (GOOG (10 3)))
     (num_filtered_rows   3)
     (num_unfiltered_rows 3))
    (((MSFT (5  0.5))
      (AAPL (10 1))
      (VOD  (10 2))
      (GOOG (10 3)))
     (num_filtered_rows   4)
     (num_unfiltered_rows 4))
    (((AAPL (10 1))
      (VOD  (10 2))
      (GOOG (10 3)))
     (num_filtered_rows   3)
     (num_unfiltered_rows 4))
    (((AAPL (10 1))
      (VOD  (10 2))
      (GOOG (10 3)))
     (num_filtered_rows   3)
     (num_unfiltered_rows 4))
    (((AAPL (10 1))
      (VOD  (10 2))
      (GOOG (10 3)))
     (num_filtered_rows   3)
     (num_unfiltered_rows 4))
    (((AAPL (10 1))
      (GOOG (10 3)))
     (num_filtered_rows   2)
     (num_unfiltered_rows 3))
    |}]
;;

let%expect_test "[initial_sort] runs once per collation and once per order change - \
                 never on data updates, and not for orders that don't sort"
  =
  let sorts = ref [] in
  let initial_sort order ~compare arr =
    sorts := order :: !sorts;
    Array.sort arr ~compare
  in
  let t =
    Test.init_test ~do_collate:(do_collate ~initial_sort) ~order:Order.By_price_and_key ()
  in
  let stabilize_and_print_sorts () =
    let (_ : Test.Concrete.t) = Test.get_res t in
    print_s [%sexp (List.rev !sorts : Order.t list)]
  in
  stabilize_and_print_sorts ();
  [%expect {| (By_price_and_key) |}];
  (* Data updates maintain the existing sort incrementally. *)
  Test.modify_map_and_stabilize t ~f:(fun map -> Map.set map ~key:"MSFT" ~data:(5, 0.5));
  stabilize_and_print_sorts ();
  [%expect {| (By_price_and_key) |}];
  (* [By_symbol] is [Unchanged]: nothing is sorted, so there is nothing to hook. *)
  Test.set_collate t ~order:Order.By_symbol;
  stabilize_and_print_sorts ();
  [%expect {| (By_price_and_key) |}];
  Test.set_collate t ~order:Order.By_price;
  stabilize_and_print_sorts ();
  [%expect {| (By_price_and_key By_price) |}]
;;

let%expect_test "[initial_sort] is trusted, not verified: an implementation that \
                 disagrees with [compare] (a caller bug) silently produces broken output"
  =
  (* Sort by symbol even though the order asks for by-price: the resulting map is not
     sorted by its own comparator, so downstream traversals lose rows. *)
  let initial_sort _order ~compare:(_ : _ -> _ -> int) arr =
    Array.sort arr ~compare:(fun (((k1 : string), _), (_ : int * float)) ((k2, _), _) ->
      String.compare k1 k2)
  in
  let t =
    Test.init_test ~do_collate:(do_collate ~initial_sort) ~order:Order.By_price_and_key ()
  in
  Test.print_res t;
  [%expect
    {|
    (((AAPL (10 1)))
     (num_filtered_rows   3)
     (num_unfiltered_rows 3))
    |}]
;;
