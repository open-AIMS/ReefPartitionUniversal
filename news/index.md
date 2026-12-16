# Changelog

## ReefPartitionUniversal 1.1.0

### Changes in results

- Results with a single depth variable (the default) are unchanged.
- Results change when
  [`prepare_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/prepare_mst.md),
  [`reef_skater()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater.md),
  [`reef_skater_fast()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater_fast.md)
  or
  [`constrained_hclust_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/constrained_hclust_mst.md)
  is used with several `additional_variable_cols`. Each variable is now
  scaled and weighted separately, where before their differences were
  summed first and then scaled together.
- Results of
  [`reef_skater_fast()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater_fast.md)
  also change when it is used with any variable other than
  `depth_standard` (see “Bug fixes”).

### New features

- [`prepare_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/prepare_mst.md)
  now builds the minimum spanning tree from any number of
  `additional_variable_cols`, computing one edge cost per variable.
  `mst_alpha` can be a single value (the total weight of the variables,
  shared equally) or one value per variable, so each variable gets its
  own weight independently of the others; geographic distance receives
  `1 - sum(mst_alpha)`. With one variable the tree is identical to
  previous versions. A variable with no variation now contributes zero
  cost instead of NaN.
- [`reef_skater_fast()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater_fast.md)
  gains an explicit `mst_alpha` argument and passes
  `additional_variable_cols` on to
  [`prepare_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/prepare_mst.md).

### Bug fixes

- [`reef_skater_fast()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater_fast.md)
  used `additional_variable_cols` for the clustering step but built the
  minimum spanning tree on the default `depth_standard` column, because
  the argument never reached
  [`prepare_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/prepare_mst.md).
  Using any variable other than depth either failed (no `depth_standard`
  column) or still shaped the tree by depth.
  [`reef_skater()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater.md)
  and
  [`constrained_hclust_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/constrained_hclust_mst.md)
  already passed the variables on.

## ReefPartitionUniversal 1.0.2

### Bug fixes

- Fixed a bug in
  [`prepare_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/prepare_mst.md)
  (internal helper
  [`neighborsDataFrame()`](https://open-aims.github.io/ReefPartitionUniversal/reference/neighborsDataFrame.md))
  where edge costs computed by
  [`spdep::nbcosts()`](https://r-spatial.github.io/spdep/reference/nbcosts.html)
  were being paired with the wrong edges, because
  [`neighborsDataFrame()`](https://open-aims.github.io/ReefPartitionUniversal/reference/neighborsDataFrame.md)’s
  [`merge()`](https://rspatial.github.io/terra/reference/merge.html)-based
  implementation silently reordered rows relative to `nbcosts()`’s
  natural per-node order. This corrupted MST edge weights whenever
  `mst_alpha > 0` (impact proportional to `mst_alpha`; `mst_alpha = 0`
  was unaffected). Affects
  [`prepare_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/prepare_mst.md),
  and transitively
  [`reef_skater()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater.md),
  [`reef_skater_fast()`](https://open-aims.github.io/ReefPartitionUniversal/reference/reef_skater_fast.md),
  and
  [`constrained_hclust_mst()`](https://open-aims.github.io/ReefPartitionUniversal/reference/constrained_hclust_mst.md)
  when called with `mst_alpha > 0`.
  [`constrained_hclust()`](https://open-aims.github.io/ReefPartitionUniversal/reference/constrained_hclust.md)
  (called directly) and
  [`hclust_geo()`](https://open-aims.github.io/ReefPartitionUniversal/reference/hclust_geo.md)
  were not affected.
