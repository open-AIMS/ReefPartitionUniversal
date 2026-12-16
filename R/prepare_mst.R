#' Create a minimum spanning tree from geographic coordinates of points and extracted
#' data.
#'
#' @description Take a dataframe of points `points` and create a minimum spanning tree
#'   between pixel coordinates, using edge costs that are a combination of geographic
#'   distances and distances between points by `additional_variable_cols` values.
#'   For additional details on minimum spanning tree creation see igraph::mst().
#'
#' @param points sf data.frame. Holds values for pixel geometries and
#'   `additional_variable_cols`
#' @param additional_variable_cols character vector. Names of the columns to extract
#'   additional (non-geometric) data from for cost weighting. Any number of numeric
#'   columns can be given and they do not need to be depth (or depth-derived): the
#'   edge cost of each variable is computed from that column alone.
#' @param mst_alpha numeric. Weighting applied to `additional_variable_cols`
#'   distances in edge cost weighting when combining with geographic distances.
#'   Either a single value or one value per variable (in the order of
#'   `additional_variable_cols`; names, if given, must match the columns).
#'   \itemize{
#'     \item A single value is the total weight of all variables, shared equally
#'       between them (each variable gets `mst_alpha / length(additional_variable_cols)`).
#'       With one variable this is the original behaviour.
#'     \item A vector gives each variable its own weight, independently of the others.
#'   }
#'   The geographic distance receives the remainder, `1 - sum(mst_alpha)`, so the sum
#'   must be between 0 and 1. Default = 0.5 (same weight for the variable(s) as a
#'   whole and for geographic distance).
#' @param hex_resolution integer. H3 hex resolution of pixels. Default = 12.
#'
#' @details Each edge of the Delaunay triangulation gets the cost
#'   `sqrt((1 - sum(alpha)) * L^2 + sum_v(alpha_v * W_v^2))`, where `L` is the
#'   z-scored edge length and `W_v` the z-scored absolute difference (manhattan
#'   distance) between the two end points in variable `v`. A variable with no
#'   variation among the points contributes zero cost.
#'
#' @return igraph::mst Minimum spanning tree object.
#'
#' @importFrom dplyr mutate
#'
#' @export
#'
prepare_mst <- function(
  points,
  additional_variable_cols = c("depth_standard"),
  mst_alpha = 0.5,
  hex_resolution = 12
) {
  var_weights <- resolve_mst_alpha(mst_alpha, additional_variable_cols)
  geo_weight <- 1 - sum(var_weights)
  coords <- sf::st_centroid(sf::st_geometry(points))

  var_data <- sf::st_drop_geometry(points)
  if (!all(additional_variable_cols %in% names(var_data))) {
    stop(
      "Columns not found in `points`: ",
      paste(setdiff(additional_variable_cols, names(var_data)), collapse = ", ")
    )
  }

  # Triangulate edges between pixel points
  tri <- spdep::tri2nb(coords)

  # One manhattan edge cost vector per variable, so each variable can be weighted on its own
  Costs_tri <- lapply(additional_variable_cols, function(variable) {
    unlist(spdep::nbcosts(
      tri,
      data = as.numeric(var_data[[variable]]),
      method = "manhattan"
    ))
  })
  names(Costs_tri) <- additional_variable_cols

  Edges_tri <- neighborsDataFrame(tri)

  Edges_tri2 <- data.frame(
    from = as.numeric(Edges_tri$id),
    to = as.numeric(Edges_tri$id_neigh)
  )
  Network_withEdgesTri <- sfnetworks::sfnetwork(
    points,
    Edges_tri2,
    directed = FALSE
  )

  Network_withEdgesTri <- Network_withEdgesTri %>%
    tidygraph::activate("edges") %>%
    mutate(length = sfnetworks::edge_length())

  Length_scaled <- zscore(as.numeric(igraph::E(Network_withEdgesTri)$length))

  Eucliden_weight_old <- (Length_scaled^2) * geo_weight
  for (variable in additional_variable_cols) {
    Eucliden_weight_old <- Eucliden_weight_old +
      (zscore(Costs_tri[[variable]])^2) * var_weights[[variable]]
  }
  Eucliden_weight_old <- sqrt(Eucliden_weight_old)
  igraph::E(Network_withEdgesTri)$weight <- Eucliden_weight_old

  # Triangulation
  mst_tri <- igraph::mst(
    Network_withEdgesTri,
    weights = igraph::E(Network_withEdgesTri)$weight
  ) #+Length_scaled)

  mst_tri
}

#' Z-score a numeric vector; a constant vector (zero or undefined sd) gives zeros
#' instead of NaN so that a variable with no variation drops out of the edge cost.
#' @noRd
zscore <- function(x) {
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) {
    return(rep(0, length(x)))
  }
  (x - mean(x)) / s
}

#' Turn `mst_alpha` into one weight per variable and check it is usable.
#'
#' @param mst_alpha numeric. A single value (shared equally between the variables)
#'   or one value per variable; see `prepare_mst()`.
#' @param additional_variable_cols character vector. Variable names.
#' @return Named numeric vector, one weight per variable, summing to at most 1.
#' @noRd
resolve_mst_alpha <- function(mst_alpha, additional_variable_cols) {
  n_var <- length(additional_variable_cols)
  if (n_var < 1) {
    stop("`additional_variable_cols` must name at least one column.")
  }
  if (!is.numeric(mst_alpha) || anyNA(mst_alpha) || any(mst_alpha < 0)) {
    stop("`mst_alpha` must be numeric and non-negative.")
  }
  if (length(mst_alpha) == 1) {
    weights <- rep(mst_alpha / n_var, n_var)
  } else if (length(mst_alpha) == n_var) {
    if (!is.null(names(mst_alpha))) {
      if (!setequal(names(mst_alpha), additional_variable_cols)) {
        stop("Names of `mst_alpha` must match `additional_variable_cols`.")
      }
      mst_alpha <- mst_alpha[additional_variable_cols]
    }
    weights <- as.numeric(mst_alpha)
  } else {
    stop(
      "`mst_alpha` must have length 1 or one value per variable (",
      n_var, "), not ", length(mst_alpha), "."
    )
  }
  if (sum(weights) > 1 + 1e-8) {
    stop(
      "`mst_alpha` weights sum to ", format(sum(weights)),
      " but must sum to at most 1 (the geographic distance gets the remainder)."
    )
  }
  stats::setNames(weights, additional_variable_cols)
}

#' Convert an spdep::nb neighbors object into a dataframe with columns `id`
#' and `id_neigh`, one row per (node, neighbor) pair, in the same natural
#' per-node order that `spdep::nbcosts()` produces its cost vector in.
#'
#' Originally adapted from package `expp` (function copied on 2025-01-20 to
#' avoid an `expp` dependency, as that package is no longer maintained).
#' Reimplemented with direct vectorized indexing (instead of `expp`'s
#' `merge()`-based join) because `merge()` sorts its output by join key,
#' which silently reordered rows relative to `nb`'s natural order and desynced
#' this function's output from `spdep::nbcosts()`'s output when the two were
#' zipped together by position in `prepare_mst()`.
neighborsDataFrame <- function(nb) {
  stopifnot(inherits(nb, "nb"))

  k <- unlist(mapply(rep, seq_along(nb), sapply(nb, length), SIMPLIFY = FALSE))
  k_nb <- unlist(nb)
  region_id <- attributes(nb)$region.id

  data.frame(id = region_id[k], id_neigh = region_id[k_nb])
}
