
context("Functions .importOutput")

test_that("Test the general behaviour of .match_legacy_argument_timestep()", {
  
  val <- .match_legacy_argument_timestep(timestep = "hourly")
  testthat::expect_equal(val, "hour")

  val <- .match_legacy_argument_timestep(timestep = "daily")
  testthat::expect_equal(val, "day")

  val <- .match_legacy_argument_timestep(timestep = "weekly")
  testthat::expect_equal(val, "week")

  val <- .match_legacy_argument_timestep(timestep = "monthly")
  testthat::expect_equal(val, "month")

  val <- .match_legacy_argument_timestep(timestep = "annual")
  testthat::expect_equal(val, "year")
})


test_that("Test the general behaviour of .match_legacy_argument_mcyears()", {
  
  val <- .match_legacy_argument_mcyears(mcyears = NULL)
  testthat::expect_true(inherits(x = val, what = "list"))
  testthat::expect_equal(length(val), 2)
  testthat::expect_equal(names(val), c("scenario", "mcyear_filter"))
  testthat::expect_true(val[["scenario"]])
  testthat::expect_null(val[["mcyear_filter"]])
  
  val <- .match_legacy_argument_mcyears(mcyears = c(1, 3, 5))
  testthat::expect_true(inherits(x = val, what = "list"))
  testthat::expect_equal(length(val), 2)
  testthat::expect_equal(names(val), c("scenario", "mcyear_filter"))
  testthat::expect_false(val[["scenario"]])
  testthat::expect_equal(val[["mcyear_filter"]], c(0, 2, 4))
})


test_that("Test the general behaviour of .extract_info_from_metadata_view()", {
  
  val <- .extract_info_from_metadata_view(id_view = "area")
  testthat::expect_true(inherits(x = val, what = "list"))
  testthat::expect_equal(length(val), 2)
  testthat::expect_equal(names(val), c("pattern_file", "pattern_legacy"))
  testthat::expect_equal(val[["pattern_file"]], "area")
  testthat::expect_null(val[["pattern_legacy"]])
  
  val <- .extract_info_from_metadata_view(id_view = "thermal")
  testthat::expect_true(inherits(x = val, what = "list"))
  testthat::expect_equal(length(val), 2)
  testthat::expect_equal(names(val), c("pattern_file", "pattern_legacy"))
  testthat::expect_equal(val[["pattern_file"]], "thermal")
  testthat::expect_equal(val[["pattern_legacy"]], "details")
  
  val <- .extract_info_from_metadata_view(id_view = "renewable")
  testthat::expect_true(inherits(x = val, what = "list"))
  testthat::expect_equal(length(val), 2)
  testthat::expect_equal(names(val), c("pattern_file", "pattern_legacy"))
  testthat::expect_equal(val[["pattern_file"]], "renewable")
  testthat::expect_equal(val[["pattern_legacy"]], "details-res")
  
  val <- .extract_info_from_metadata_view(id_view = "sts")
  testthat::expect_true(inherits(x = val, what = "list"))
  testthat::expect_equal(length(val), 2)
  testthat::expect_equal(names(val), c("pattern_file", "pattern_legacy"))
  testthat::expect_equal(val[["pattern_file"]], "storage")
  testthat::expect_equal(val[["pattern_legacy"]], "details-STstorage")
  
  val <- .extract_info_from_metadata_view(id_view = "link")
  testthat::expect_true(inherits(x = val, what = "list"))
  testthat::expect_equal(length(val), 2)
  testthat::expect_equal(names(val), c("pattern_file", "pattern_legacy"))
  testthat::expect_equal(val[["pattern_file"]], "link")
  testthat::expect_null(val[["pattern_legacy"]])
})


test_that("Test the general behaviour of .select_cols_parquet_to_keep()", {
  
  # MC all
  test_args <- list("mcYears" = list("scenario" = TRUE))
  
  val <- .select_cols_parquet_to_keep(id_view = "thermal", args = test_args)
  testthat::expect_equal(length(val), 6)
  testthat::expect_equal(val, c("metric_id", "metric_location", "view_date", "metric_value", "breakdown_properties", "scenario_stat"))

  val <- .select_cols_parquet_to_keep(id_view = "area", args = test_args)
  testthat::expect_equal(length(val), 6)
  testthat::expect_equal(val, c("metric_id", "metric_location", "view_date", "metric_value", "breakdown_properties", "scenario_stat"))
  
  # MC ind
  test_args <- list("mcYears" = list("scenario" = FALSE))
  
  val <- .select_cols_parquet_to_keep(id_view = "thermal", args = test_args)
  testthat::expect_equal(length(val), 6)
  testthat::expect_equal(val, c("metric_id", "metric_location", "view_date", "metric_value", "breakdown_properties", "scenario_id"))

  val <- .select_cols_parquet_to_keep(id_view = "area", args = test_args)
  testthat::expect_equal(length(val), 6)
  testthat::expect_equal(val, c("metric_id", "metric_location", "view_date", "metric_value", "breakdown_properties", "scenario_id"))
})


test_that("Test the general behaviour of .convert_link_to_legacy()", {
  
  val <- .convert_link_to_legacy(link = "zone1_zone2")
  testthat::expect_equal(val, "zone1 - zone2")
})


test_that("Test the general behaviour of .filter_dt_by_location()", {
  
  # id_view not equal to link
  dt_init <- data.table("metric_location" = c(rep("be", 5), rep("de", 5)), "metric_value" = seq(1,10))
  
  res <- .filter_dt_by_location(dt = dt_init, id_view = "area", location = NULL)
  testthat::expect_equal(nrow(res), 10)
  testthat::expect_equal(res$metric_location, c(rep("be", 5), rep("de", 5)))

  res <- .filter_dt_by_location(dt = dt_init, id_view = "area", location = c("be"))
  testthat::expect_equal(nrow(res), 5)
  testthat::expect_equal(res$metric_location, rep("be", 5))
  
  # id_view equal to link
  dt_init <- data.table("metric_location" = c(rep("be_de", 5), rep("be_fr", 5)), "metric_value" = seq(1,10))
  
  res <- .filter_dt_by_location(dt = dt_init, id_view = "link", location = NULL)
  testthat::expect_equal(nrow(res), 10)
  testthat::expect_equal(res$metric_location, c(rep("be - de", 5), rep("be - fr", 5)))

  res <- .filter_dt_by_location(dt = dt_init, id_view = "link", location = c("be - fr"))
  testthat::expect_equal(nrow(res), 5)
  testthat::expect_equal(res$metric_location, rep("be - fr", 5))
})


test_that("Test the general behaviour of .rename_to_legacy_colnames()", {
  
  dt_init <- data.table("metric_location" = rep("be", 10),
                        "scenario_id" = c(rep(1,5), rep(2,5)),
                        "view_date" = rep(paste0("date",seq(1, 5)),2),
                        "metric_value" = c(5,9,56,13,46,56,13,46,26,496)
                        )
  
  res <- .rename_to_legacy_colnames(dt = copy(dt_init), id_view = "area")
  testthat::expect_equal(names(res), c("area", "mcYear", "time", "metric_value"))

  res <- .rename_to_legacy_colnames(dt = copy(dt_init), id_view = "link")
  testthat::expect_equal(names(res), c("link", "mcYear", "time", "metric_value"))

  dt_init <- data.table("metric_location" = rep("be", 10),
                        "scenario_stat" = c(rep("exp",5), rep("std",5)),
                        "view_date" = rep(paste0("date",seq(1, 5)),2),
                        "metric_value" = c(5,9,56,13,46,56,13,46,26,496)
                        )  

  res <- .rename_to_legacy_colnames(dt = copy(dt_init), id_view = "area")
  testthat::expect_equal(names(res), c("area", "scenario_stat", "time", "metric_value"))

  res <- .rename_to_legacy_colnames(dt = copy(dt_init), id_view = "link")
  testthat::expect_equal(names(res), c("link", "scenario_stat", "time", "metric_value"))
})


test_that("Test the general behaviour of .apply_dcast_to_res_output()", {
  
  dt_init <- data.table("area" = rep("be", 10),
                        "mcYear" = c(rep(1,5), rep(2,5)),
                        "time" = rep(paste0("date",seq(1, 5)),2),
                        "RPACKAGE_DISPLAYED_NAME" = c(rep("metric1", 5), rep("metric2", 5 )),
                        "metric_value" = c(5,9,56,13,46,56,13,46,26,496)
                        )
  
  res <- .apply_dcast_to_res_output(dt = dt_init)
  testthat::expect_true(inherits(x = res, what = "data.table"))
  testthat::expect_equal(names(res), c("area", "mcYear", "time", "metric1", "metric2"))
})
