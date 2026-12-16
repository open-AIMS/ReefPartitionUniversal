# testing fast skater functioning using pregenerated random data

# Define shared testing data that is valid
source(test_path("setup_test_inputs.R"))

extracted_points <- extract_point_pixels(
  reef_polygon,
  habitat_raster,
  add_var_raster,
  habitat_categories,
  output_epsg = 3112
)
extracted_points <- extracted_points[!is.na(extracted_points$depth), ]

# Perform formatting that is conducted in cluster_reef_pixels
extracted_points <- dplyr::distinct(extracted_points)
extracted_points$X_standard <- scale(extracted_points$X)
extracted_points$Y_standard <- scale(extracted_points$Y)
extracted_points$depth_standard <- scale(extracted_points$depth)

habitat_points <- extracted_points[extracted_points$habitat == 1, ]
habitat_points$UNIQUE_ID <- "test_reef"

desired_points <- 50
res <- 0.25 * 111320

# Test outputs of reef_skater_fast function when used with pregenerated data
clustered_points <- reef_skater_fast(
  habitat_points,
  site_size = 50 * (res * res),
  point_area = res * res # Set desired number of points per cluster to 100
)

# Test number of clusters is roughly equal
test_that("number of clusters", {
  expect_equal(
    length(unique(clustered_points$site_id)),
    nrow(clustered_points) / 50,
    tolerance = 0.4
  )
})

test_that("ensure all required columns are present in output", {
  expect_true(all(
    c(
      "habitat",
      "X_standard",
      "Y_standard",
      "depth_standard",
      "UNIQUE_ID",
      "site_id",
      "geometry"
    ) %in%
      names(clustered_points)
  ))
})

test_that("ensure geometries are points", {
  expect_true(inherits(sf::st_geometry(clustered_points), "sfc_POINT"))
})

# ---- variables other than depth ----------------------------------------------------------------

set.seed(42)
habitat_points$turb_standard <- as.numeric(scale(
  as.numeric(habitat_points$depth_standard) * 0.5 + stats::rnorm(nrow(habitat_points))
))

test_that("reef_skater_fast builds the tree on additional_variable_cols (no depth column needed)", {
  no_depth <- habitat_points[, setdiff(names(habitat_points), "depth_standard")]
  expect_no_error(suppressMessages(
    turb_clustered <- reef_skater_fast(
      no_depth,
      additional_variable_cols = "turb_standard",
      site_size = 50 * (res * res),
      point_area = res * res
    )
  ))
  expect_true("site_id" %in% names(turb_clustered))
})

test_that("reef_skater_fast accepts one mst_alpha per variable", {
  expect_no_error(suppressMessages(
    both_clustered <- reef_skater_fast(
      habitat_points,
      additional_variable_cols = c("depth_standard", "turb_standard"),
      mst_alpha = c(0.3, 0.2),
      site_size = 50 * (res * res),
      point_area = res * res
    )
  ))
  expect_true("site_id" %in% names(both_clustered))
})
