# Create a minimum spanning tree from geographic coordinates of points and extracted data.

Take a dataframe of points `points` and create a minimum spanning tree
between pixel coordinates, using edge costs that are a combination of
geographic distances and distances between points by
`additional_variable_cols` values. For additional details on minimum
spanning tree creation see igraph::mst().

## Usage

``` r
prepare_mst(
  points,
  additional_variable_cols = c("depth_standard"),
  mst_alpha = 0.5,
  hex_resolution = 12
)
```

## Arguments

- points:

  sf data.frame. Holds values for pixel geometries and
  `additional_variable_cols`

- additional_variable_cols:

  character vector. Names of the columns to extract additional
  (non-geometric) data from for cost weighting. Any number of numeric
  columns can be given and they do not need to be depth (or
  depth-derived): the edge cost of each variable is computed from that
  column alone.

- mst_alpha:

  numeric. Weighting applied to `additional_variable_cols` distances in
  edge cost weighting when combining with geographic distances. Either a
  single value or one value per variable (in the order of
  `additional_variable_cols`; names, if given, must match the columns).

  - A single value is the total weight of all variables, shared equally
    between them (each variable gets
    `mst_alpha / length(additional_variable_cols)`). With one variable
    this is the original behaviour.

  - A vector gives each variable its own weight, independently of the
    others.

  The geographic distance receives the remainder, `1 - sum(mst_alpha)`,
  so the sum must be between 0 and 1. Default = 0.5 (same weight for the
  variable(s) as a whole and for geographic distance).

- hex_resolution:

  integer. H3 hex resolution of pixels. Default = 12.

## Value

igraph::mst Minimum spanning tree object.

## Details

Each edge of the Delaunay triangulation gets the cost
`sqrt((1 - sum(alpha)) * L^2 + sum_v(alpha_v * W_v^2))`, where `L` is
the z-scored edge length and `W_v` the z-scored absolute difference
(manhattan distance) between the two end points in variable `v`. A
variable with no variation among the points contributes zero cost.
