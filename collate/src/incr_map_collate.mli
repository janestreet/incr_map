@@ portable

open! Core
module Collate_params = Collate_protocol.Collate_params
module (Collated @@ nonportable) = Collate_protocol.Collated
module (Store_params @@ nonportable) = Incr_memoize.Store_params
module Compare = Collate_protocol.Compare

module Instrumentation : sig
  (** Gives an instrumentation hook at various points into the phases of
      [Incr_map_collate]. *)
  type t =
    { key_to_rank : Incr_map.Instrumentation.t
    (** Invoked when converting the key range to a rank range *)
    ; subrange_by_rank : Incr_map.Instrumentation.t
    (** Invoked when [subrange_by_rank] is computed, to compute the reduced range *)
    ; filter : Incr_map.Instrumentation.t (** Invoked when the filter is computed *)
    ; fold : Incr_map.Instrumentation.t
    (** Invoked at the end when folding back into the resulting data structure *)
    ; sort : Incr_map.Instrumentation.t (** Invoked when the dataset is being sorted *)
    }
end

module Filter : sig
  (** The filtering strategy is fixed when [collate] builds its Incremental graph. Changes
      to [Collate_params.filter] do not change the strategy. *)
  type ('k, 'v, 'filter, 'cmp, 'w) t

  (** Most callers should use [by_predicate]. When the filter changes, its predicate is
      applied before or after sorting according to [operation_order], and the collation
      below that point is rebuilt. This is usually cheap for small-to-medium inputs. *)
  val by_predicate
    :  ?operation_order:[ `Filter_first | `Sort_first ]
         (** default: [`Sort_first]. Use [`Filter_first] only after benchmarking both
             orders. *)
    -> filter_equal:('filter -> 'filter -> bool)
    -> filter_to_predicate:('filter -> (key:'k -> data:'v -> bool) option)
    -> unit
    -> ('k, 'v, 'filter, 'cmp, 'w) t

  (** Use [by_precomputed_subset rows] when the caller already maintains an exact filtered
      subset and wants changes to it applied incrementally. [rows] must contain the same
      values as the input, and [Collate_params.filter] is ignored. *)
  val by_precomputed_subset
    :  (('k, 'v, 'cmp) Map.t, 'w) Incremental.t
    -> ('k, 'v, 'filter, 'cmp, 'w) t
end

module Fold : sig
  type ('k, 'v, 'acc) t = private
    { init : 'acc
    ; add : key:'k -> data:'v -> 'acc -> 'acc
    ; remove : key:'k -> data:'v -> 'acc -> 'acc
    ; update : (key:'k -> old_data:'v -> new_data:'v -> 'acc -> 'acc) option
    ; finalize : ('acc -> 'acc) option
    ; revert_to_init_when_empty : bool
    }

  val create
    :  ?revert_to_init_when_empty:bool
    -> init:'acc
    -> add:(key:'k -> data:'v -> 'acc -> 'acc)
    -> ?update:(key:'k -> old_data:'v -> new_data:'v -> 'acc -> 'acc)
    -> remove:(key:'k -> data:'v -> 'acc -> 'acc)
    -> ?finalize:('acc -> 'acc)
    -> unit
    -> ('k, 'v, 'acc) t
end

type ('k, 'v, 'cmp, 'fold_result, 'w) t

(** Perform filtering, sorting and restricting to ranges.

    The [Collate_params.t Incr.t] contains the parameters for filtering and sorting, and
    ranges. It can be updated incrementally, but note that filtering & sorting isn't
    really incremental on filter & order since we [bind] to these.

    [Collate_params.filter] and [Collate_params.order] can change incrementally.
    [Filter.t] and [Compare.t] specify how to interpret them. *)
val collate
  :  ?initial_sort:
       ('order
        -> compare:(('k * 'v) * 'v -> ('k * 'v) * 'v -> int)
        -> (('k * 'v) * 'v) array
        -> unit)
       (** The sorting implementation used whenever the sort is computed from scratch:
           once per collation instance, and again on every order change. Incremental
           updates to an already-sorted collation never use it.

           When the filter uses [`Filter_first], this is also invoked on every filter
           change, since that requires re-sorting the filtered fields.

           It is called with the current order and the rows as an array of
           [(key, value), value] elements (treat elements as opaque), and must leave the
           array sorted exactly as [Array.sort ~compare] (the default) would; [compare] is
           total and never judges two elements equal. The result is trusted, not verified. *)
  -> ?instrumentation:Instrumentation.t
  -> filter:('k, 'v, 'filter, 'cmp, 'w) Filter.t
  -> order_equal:('order -> 'order -> bool)
  -> order_to_compare:('order -> ('k, 'v, 'cmp) Compare.t)
  -> (('k, 'v, 'cmp) Map.t, 'w) Incremental.t
  -> (('k, 'filter, 'order) Collate_params.t, 'w) Incremental.t
  -> ('k, 'v, 'cmp, unit, 'w) t

val collate_and_fold
  :  ?initial_sort:
       ('order
        -> compare:(('k * 'v) * 'v -> ('k * 'v) * 'v -> int)
        -> (('k * 'v) * 'v) array
        -> unit) (** See [collate]. *)
  -> ?instrumentation:Instrumentation.t
  -> filter:('k, 'v, 'filter, 'cmp, 'w) Filter.t
  -> order_equal:('order -> 'order -> bool)
  -> order_to_compare:('order -> ('k, 'v, 'cmp) Compare.t)
  -> fold:('k, 'v, 'fold_result) Fold.t
  -> (('k, 'v, 'cmp) Map.t, 'w) Incremental.t
  -> (('k, 'filter, 'order) Collate_params.t, 'w) Incremental.t
  -> ('k, 'v, 'cmp, 'fold_result, 'w) t

(** Gets the collated data produced by a collation function like [collate]. *)
val collated : ('k, 'v, _, 'fold_result, 'w) t -> (('k, 'v) Collated.t, 'w) Incremental.t

(** A function for finding the index into the collated map of a particular key. The
    resulting index is "pre-range-restriction", which means that even if the key is not in
    the collation range, [key_rank] can still respond with its index. However, the index
    is after filtering and ordering, which means that if it is filtered out of the map (or
    isn't in the original map), then the result will be [None]. *)
val key_rank : ('k, _, _, 'fold_result, 'w) t -> ('k -> int option, 'w) Incremental.t

module Key_rank : sig
  (** This [Key_rank] module and it's associated [key_rank'] accessor function are
      primarily used to allow key ranking to move between threads using OCaml's
      portability mode. If you dont' care about using [Incr_map_collate] in a separate
      thread, then you can ignore this and just use the regular [key_rank] function. *)

  type ('k
       , 'v
       , 'cmp)
       t :
       value mod contended portable with 'k with 'v with ('k, 'cmp) Comparator.t

  val lookup : ('k, _, _) t -> 'k -> int option
end

val key_rank'
  :  ('k, 'v, 'cmp, 'fold_result, 'w) t
  -> (('k, 'v, 'cmp) Key_rank.t, 'w) Incremental.t

val fold_result : (_, _, _, 'fold_result, 'w) t -> ('fold_result, 'w) Incremental.t

module (With_caching @@ nonportable) : sig
  (** A version of [collate] with caching.

      We use [Incr_memoize] to cache incremental nodes for the result of a particular:

      - [order],
      - [(order, filter)], and
      - [(order, filter, range_bucket)]

      so that even if the [Collate_params.t Incr.t] changes, as long as it changes back
      before the result is evicted from the cache, we can resume a cached incremental
      computation instead of discarding it and computing it from scratch.

      Note that if an earlier incremental node is evicted from its cache, its children in
      subsequent caches are no longer used. This is to ensure we don't duplicate
      computations from building later nodes on top of semantically identical but
      physically distinct earlier nodes.

      For example, if the [order] cache is LRU with size 2, and [order_filter_range] is
      LRU with size 10, you could get 10 cached final values if they only use two distinct
      orderings, but if they were to each have a distinct ordering, only two will be
      usable. *)

  module Range_memoize_bucket : sig
    type t [@@deriving sexp_of, equal, hash, compare]

    include Comparable.S_plain with type t := t
  end

  module Filter : sig
    type ('k, 'v, 'filter) t

    (** Creates a cacheable predicate-style filter. The cacheable APIs intentionally
        support more limited filters than the non-cacheable APIs. *)
    val create
      :  filter_equal:('filter -> 'filter -> bool)
      -> filter_to_predicate:('filter -> (key:'k -> data:'v -> bool) option)
      -> ('k, 'v, 'filter) t
  end

  val collate__sort_first
    :  filter:('k, 'v, 'filter) Filter.t
    -> order_equal:('order -> 'order -> bool)
    -> ?order_cache_params:'order Store_params.t (** default: alist of size 10 *)
    -> ?order_filter_cache_params:('order * 'filter) Store_params.t
         (** default: alist of size 30 *)
    -> ?order_filter_range_cache_params:
         ('order * 'filter * Range_memoize_bucket.t) Store_params.t
         (** default: alist of size 50 *)
    -> ?range_memoize_bucket_size:int
    -> ?instrumentation:Instrumentation.t
    -> order_to_compare:('order -> ('k, 'v, 'cmp) Compare.t)
    -> (('k, 'v, 'cmp) Map.t, 'w) Incremental.t
    -> (('k, 'filter, 'order) Collate_params.t, 'w) Incremental.t
    -> ('k, 'v, 'cmp, unit, 'w) t

  (** Like [collate__sort_first], with a fold over the filtered rows before range
      restriction. *)
  val collate_and_fold__sort_first
    :  filter:('k, 'v, 'filter) Filter.t
    -> order_equal:('order -> 'order -> bool)
    -> ?order_cache_params:'order Store_params.t (** default: alist of size 10 *)
    -> ?order_filter_cache_params:('order * 'filter) Store_params.t
         (** default: alist of size 30 *)
    -> ?order_filter_range_cache_params:
         ('order * 'filter * Range_memoize_bucket.t) Store_params.t
         (** default: alist of size 50 *)
    -> ?range_memoize_bucket_size:int
    -> ?instrumentation:Instrumentation.t
    -> order_to_compare:('order -> ('k, 'v, 'cmp) Compare.t)
    -> fold:('k, 'v, 'fold_result) Fold.t
    -> (('k, 'v, 'cmp) Map.t, 'w) Incremental.t
    -> (('k, 'filter, 'order) Collate_params.t, 'w) Incremental.t
    -> ('k, 'v, 'cmp, 'fold_result, 'w) t
end
