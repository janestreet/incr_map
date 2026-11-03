open! Core
module Incr = Incremental.Make ()
open Incr_map_collate
module Quickcheck_generators = Collate_protocol_test.Quickcheck_generators
module Filter = Quickcheck_generators.Filter

module Order = struct
  include Quickcheck_generators.Order

  let to_compare : t -> (string, int, String.comparator_witness) Compare.t = function
    | Unchanged -> Compare.Unchanged
    | Reversed_keys -> Compare.Reversed
    | Value_asc -> Compare.Custom_by_value { compare = Int.compare }
    | Value_desc -> Compare.Custom_by_value { compare = (fun a b -> Int.compare b a) }
  ;;
end

(* Test harness *)
module Test_harness = struct
  module Key = String
  module Value = Int

  type t =
    { map_var : Value.t Key.Map.t Incr.Var.t
    ; params_var : (Key.t, Filter.t, Order.t) Collate_params.t Incr.Var.t
    ; incremental_result :
        ( Key.t
          , Value.t
          , Key.comparator_witness
          , unit
          , Incr.state_witness )
          Incr_map_collate.t
    ; incremental_observer : (Key.t, Value.t) Collated.t Incr.Observer.t
    }

  let create ~operation_order map params =
    let map_var = Incr.Var.create map in
    let params_var = Incr.Var.create params in
    let incremental_result =
      Incr_map_collate.collate
        ~filter:
          (Incr_map_collate.Filter.by_predicate
             ~operation_order
             ~filter_equal:Filter.equal
             ~filter_to_predicate:Filter.to_predicate
             ())
        ~order_equal:Order.equal
        ~order_to_compare:Order.to_compare
        (Incr.Var.watch map_var)
        (Incr.Var.watch params_var)
    in
    let incremental_observer =
      incremental_result |> Incr_map_collate.collated |> Incr.observe
    in
    { map_var; params_var; incremental_result; incremental_observer }
  ;;

  let get_incremental_result t =
    Incr.stabilize ();
    Incr.Observer.value_exn t.incremental_observer
  ;;
end

(* The actual bisimulation test *)
let%test_unit "collate bisimulation (with bugs 1 and 2 fixed)" =
  Quickcheck.test
    ~sexp_of:
      [%sexp_of:
        [ `Filter_first | `Sort_first ]
        * Int.t String.Map.t
        * (String.t, Filter.t, Order.t) Collate_params.t]
    (Quickcheck.Generator.tuple3
       Quickcheck_generators.operation_order_gen
       Quickcheck_generators.small_map_gen
       Quickcheck_generators.params_gen)
    ~f:(fun (operation_order, map, params) ->
      (* Run non-incremental version *)
      let non_incr_result =
        try
          Ok
            (Collate_reference.collate
               ~operation_order
               ~filter_to_predicate:Filter.to_predicate
               ~order_to_compare:Order.to_compare
               map
               params)
        with
        | exn -> Error exn
      in
      (* Run incremental version *)
      let incr_result =
        try
          let harness = Test_harness.create ~operation_order map params in
          Ok (Test_harness.get_incremental_result harness)
        with
        | exn -> Error exn
      in
      (* Compare results *)
      match non_incr_result, incr_result with
      | Ok non_incr, Ok incr ->
        (* Don't compare the Collated.t directly because of the indexes from [opaque_map].
           [%test_result: (string, int) Collated.t] ~expect:non_incr incr; *)
        (* Compare the actual data *)
        [%test_result: (String.t * Int.t) list]
          ~expect:(Collated.to_alist non_incr)
          (Collated.to_alist incr);
        (* Compare metadata *)
        [%test_result: int]
          ~expect:(Collated.num_filtered_rows non_incr)
          (Collated.num_filtered_rows incr);
        [%test_result: int]
          ~expect:(Collated.num_unfiltered_rows non_incr)
          (Collated.num_unfiltered_rows incr);
        [%test_result: int]
          ~expect:(Collated.num_before_range non_incr)
          (Collated.num_before_range incr)
      | Error _, Error _ ->
        (* Both threw exceptions, which is fine *)
        ()
      | Ok _, Error exn ->
        raise_s
          [%message
            "Incremental version threw exception but non-incremental didn't" (exn : exn)]
      | Error exn, Ok _ ->
        raise_s
          [%message
            "Non-incremental version threw exception but incremental didn't" (exn : exn)])
;;

module Precomputed_subset_harness = struct
  type t =
    { map_var : int String.Map.t Incr.Var.t
    ; params_var : (string, Filter.t, Order.t) Collate_params.t Incr.Var.t
    ; by_predicate : (string, int) Collated.t Incr.Observer.t
    ; by_predicate_fold : int Incr.Observer.t
    ; by_precomputed_subset : (string, int) Collated.t Incr.Observer.t
    ; by_precomputed_subset_fold : int Incr.Observer.t
    }

  let create map params =
    let open Incr.Let_syntax in
    let map_var = Incr.Var.create map in
    let params_var = Incr.Var.create params in
    let map = Incr.Var.watch map_var in
    let params = Incr.Var.watch params_var in
    let fold =
      Incr_map_collate.Fold.create
        ~init:0
        ~add:(fun ~key:_ ~data sum -> sum + data)
        ~remove:(fun ~key:_ ~data sum -> sum - data)
        ()
    in
    let by_predicate =
      Incr_map_collate.collate_and_fold
        ~filter:
          (Incr_map_collate.Filter.by_predicate
             ~operation_order:`Sort_first
             ~filter_equal:Filter.equal
             ~filter_to_predicate:Filter.to_predicate
             ())
        ~order_equal:Order.equal
        ~order_to_compare:Order.to_compare
        ~fold
        map
        params
    in
    let by_predicate_fold = Incr_map_collate.fold_result by_predicate |> Incr.observe in
    let by_predicate = Incr_map_collate.collated by_predicate |> Incr.observe in
    let filtered_rows =
      let filter =
        let filter =
          let%map params in
          params.Collate_params.filter
        in
        Incr.set_cutoff filter (Incr.Cutoff.of_equal Filter.equal);
        filter
      in
      let%bind filter in
      match Filter.to_predicate filter with
      | None -> map
      | Some predicate ->
        Incr_map.filter_mapi map ~f:(fun ~key ~data ->
          Option.some_if (predicate ~key ~data) data)
    in
    let by_precomputed_subset =
      Incr_map_collate.collate_and_fold
        ~filter:(Incr_map_collate.Filter.by_precomputed_subset filtered_rows)
        ~order_equal:Order.equal
        ~order_to_compare:Order.to_compare
        ~fold
        map
        params
    in
    let by_precomputed_subset_fold =
      Incr_map_collate.fold_result by_precomputed_subset |> Incr.observe
    in
    let by_precomputed_subset =
      Incr_map_collate.collated by_precomputed_subset |> Incr.observe
    in
    { map_var
    ; params_var
    ; by_predicate
    ; by_predicate_fold
    ; by_precomputed_subset
    ; by_precomputed_subset_fold
    }
  ;;

  let check t ~here =
    Incr.stabilize ();
    let by_predicate = Incr.Observer.value_exn t.by_predicate in
    let by_predicate_fold = Incr.Observer.value_exn t.by_predicate_fold in
    let by_precomputed_subset = Incr.Observer.value_exn t.by_precomputed_subset in
    let by_precomputed_subset_fold =
      Incr.Observer.value_exn t.by_precomputed_subset_fold
    in
    [%test_result: (string * int) list]
      ~here:[ here ]
      ~expect:(Collated.to_alist by_predicate)
      (Collated.to_alist by_precomputed_subset);
    [%test_result: int]
      ~here:[ here ]
      ~expect:(Collated.num_filtered_rows by_predicate)
      (Collated.num_filtered_rows by_precomputed_subset);
    [%test_result: int]
      ~here:[ here ]
      ~expect:(Collated.num_unfiltered_rows by_predicate)
      (Collated.num_unfiltered_rows by_precomputed_subset);
    [%test_result: int]
      ~here:[ here ]
      ~expect:(Collated.num_before_range by_predicate)
      (Collated.num_before_range by_precomputed_subset);
    [%test_result: int]
      ~here:[ here ]
      ~expect:by_predicate_fold
      by_precomputed_subset_fold
  ;;

  let set_and_check t ~here map params =
    Incr.Var.set t.map_var map;
    Incr.Var.set t.params_var params;
    check t ~here
  ;;
end

let%test_unit "precomputed subset bisimulates sort-first predicate" =
  Quickcheck.test
    ~sexp_of:
      [%sexp_of:
        (Int.t String.Map.t * (String.t, Filter.t, Order.t) Collate_params.t)
        * (Int.t String.Map.t * (String.t, Filter.t, Order.t) Collate_params.t)]
    (Quickcheck.Generator.tuple2
       (Quickcheck.Generator.tuple2
          Quickcheck_generators.small_map_gen
          Quickcheck_generators.params_gen)
       (Quickcheck.Generator.tuple2
          Quickcheck_generators.small_map_gen
          Quickcheck_generators.params_gen))
    ~f:(fun ((map1, params1), (map2, params2)) ->
      let harness = Precomputed_subset_harness.create map1 params1 in
      Precomputed_subset_harness.check harness ~here:[%here];
      Precomputed_subset_harness.set_and_check
        harness
        ~here:[%here]
        map1
        { params1 with filter = params2.filter };
      Precomputed_subset_harness.set_and_check harness ~here:[%here] map2 params2;
      Precomputed_subset_harness.set_and_check
        harness
        ~here:[%here]
        map2
        { params2 with order = params1.order };
      Precomputed_subset_harness.set_and_check harness ~here:[%here] map1 params1)
;;

let%test_unit "precomputed subset rebuilds a large change" =
  let map = List.init 3000 ~f:(fun i -> Int.to_string i, i) |> String.Map.of_alist_exn in
  let params filter : (string, Filter.t, Order.t) Collate_params.t =
    { filter
    ; order = Value_asc
    ; key_range = All_rows
    ; rank_range = All_rows
    ; widen_range_by = 0, 0
    }
  in
  let harness = Precomputed_subset_harness.create map (params Value_is_even) in
  Precomputed_subset_harness.check harness ~here:[%here];
  Precomputed_subset_harness.set_and_check harness ~here:[%here] map (params Value_is_odd)
;;
