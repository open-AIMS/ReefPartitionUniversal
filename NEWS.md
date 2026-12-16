# ReefPartitionUniversal 1.1.0

## Changes in results

* Results with a single depth variable (the default) are unchanged.
* Results change when `prepare_mst()`, `reef_skater()`, `reef_skater_fast()` or
  `constrained_hclust_mst()` is used with several `additional_variable_cols`.
  Each variable is now scaled and weighted separately, where before their
  differences were summed first and then scaled together.
* Results of `reef_skater_fast()` also change when it is used with any variable
  other than `depth_standard` (see "Bug fixes").

## New features

* `prepare_mst()` now builds the minimum spanning tree from any number of
  `additional_variable_cols`, computing one edge cost per variable. `mst_alpha`
  can be a single value (the total weight of the variables, shared equally) or
  one value per variable, so each variable gets its own weight independently of
  the others; geographic distance receives `1 - sum(mst_alpha)`. With one
  variable the tree is identical to previous versions. A variable with no
  variation now contributes zero cost instead of NaN.
* `reef_skater_fast()` gains an explicit `mst_alpha` argument and passes
  `additional_variable_cols` on to `prepare_mst()`.

## Bug fixes

* `reef_skater_fast()` used `additional_variable_cols` for the clustering step
  but built the minimum spanning tree on the default `depth_standard` column,
  because the argument never reached `prepare_mst()`. Using any variable other
  than depth either failed (no `depth_standard` column) or still shaped the tree
  by depth. `reef_skater()` and `constrained_hclust_mst()` already passed the
  variables on.

# ReefPartitionUniversal 1.0.2

## Bug fixes

* Fixed a bug in `prepare_mst()` (internal helper `neighborsDataFrame()`)
  where edge costs computed by `spdep::nbcosts()` were being paired with
  the wrong edges, because `neighborsDataFrame()`'s `merge()`-based
  implementation silently reordered rows relative to `nbcosts()`'s natural
  per-node order. This corrupted MST edge weights whenever `mst_alpha > 0`
  (impact proportional to `mst_alpha`; `mst_alpha = 0` was unaffected).
  Affects `prepare_mst()`, and transitively `reef_skater()`,
  `reef_skater_fast()`, and `constrained_hclust_mst()` when called with
  `mst_alpha > 0`. `constrained_hclust()` (called directly) and
  `hclust_geo()` were not affected.
