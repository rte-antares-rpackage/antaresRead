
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


test_that("Test the general behaviour of .filter_dt_by_metric_selection()", {
  
  # thermal data.table
  dt_init <- data.table("metric_location" = c(rep("be", 5), rep("de", 5), rep("fr", 5)),
                        "metric_value" = seq(1,15),
                        "RPACKAGE_DISPLAYED_NAME" = c(rep("production", 5), rep("profit", 5), rep("production", 5))
                       )
  
  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = "production",
                                        select = "production",
                                        dynamic_cols = character(0)
                                        )
  testthat::expect_equal(nrow(res), 10)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, rep("production", 10))
  
  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = "profit",
                                        select = "profit",
                                        dynamic_cols = character(0)
                                        )
  testthat::expect_equal(nrow(res), 5)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, rep("profit", 5))
  
   res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = c("production", "min.gen", "NODU", "NNP Cost", "profit"),
                                        select = NULL,
                                        dynamic_cols = character(0)
                                        )
  testthat::expect_equal(nrow(res), 15)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, c(rep("production", 5), rep("profit", 5), rep("production", 5)))
  
  # area data.table
  dt_init <- data.table("metric_location" = rep("be", 20),
                        "metric_value" = seq(1,20),
                        "RPACKAGE_DISPLAYED_NAME" = c(rep("OV. COST", 5), rep("OP. COST", 5), rep("OIL", 5), rep("NUCLEAR", 5))
                       )
  
  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = c("OV. COST"),
                                        select = c("OV. COST", "OIL"),
                                        dynamic_cols = c("OIL", "NUCLEAR")
                                        )
  testthat::expect_equal(nrow(res), 10)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, c(rep("OV. COST", 5), rep("OIL", 5)))
  
  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = c("OV. COST"),
                                        select = c("OV. COST"),
                                        dynamic_cols = c("OIL", "NUCLEAR")
                                        )
  testthat::expect_equal(nrow(res), 5)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, rep("OV. COST", 5))
  
  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = character(0),
                                        select = c("OIL", "NUCLEAR"),
                                        dynamic_cols = c("OIL", "NUCLEAR")
                                        )
  testthat::expect_equal(nrow(res), 10)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, c(rep("OIL", 5), rep("NUCLEAR", 5)))

  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = c("OV. COST", "OP. COST"),
                                        select = NULL,
                                        dynamic_cols = c("OIL", "NUCLEAR")
                                        )
  testthat::expect_equal(nrow(res), 20)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, c(rep("OV. COST", 5), rep("OP. COST", 5), rep("OIL", 5), rep("NUCLEAR", 5)))

  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = character(0),
                                        select = c("not_a_metric", "not_this_one"),
                                        dynamic_cols = c("OIL", "NUCLEAR")
                                        )
  testthat::expect_equal(nrow(res), 20)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, c(rep("OV. COST", 5), rep("OP. COST", 5), rep("OIL", 5), rep("NUCLEAR", 5)))

  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = character(0),
                                        select = c("not_a_metric", "not_this_one", "OIL"),
                                        dynamic_cols = c("OIL", "NUCLEAR")
                                        )
  testthat::expect_equal(nrow(res), 5)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, rep("OIL", 5))

  res <- .filter_dt_by_metric_selection(dt = copy(dt_init),
                                        metric_selection = c("OV. COST"),
                                        select = c("not_a_metric", "not_this_one", "OV. COST"),
                                        dynamic_cols = c("OIL", "NUCLEAR")
                                        )
  testthat::expect_equal(nrow(res), 5)
  testthat::expect_equal(res$RPACKAGE_DISPLAYED_NAME, rep("OV. COST", 5))   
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



test_that("Test the general behaviour of is_GEMS_study()", {
  
  opts <- list("studyType" = "GEMS")
  gems_study <- is_GEMS_study(opts = opts) 
  
  testthat::expect_true(gems_study)
  
  opts <- list("studyType" = "legacy")
  gems_study <- is_GEMS_study(opts = opts) 
  
  testthat::expect_false(gems_study)
})


test_that("Test the general behaviour of .get_id_file_to_read()", {
  
  view_config <- list("view" = list("id" = "view_thermal",
                                    "taxonomy" = "antares_legacy_taxonomy",
                                    "aggregations-patterns" = list(
                                                                   list(
                                                                        "id" = "year_all",
                                                                        "time-granularity" = "year",
                                                                        "scenario" = TRUE
                                                                       ),
                                                                   list(
                                                                        "id" = "year_ind",
                                                                        "time-granularity" = "year",
                                                                         "scenario" = FALSE
                                                                       ),
                                                                   list(
                                                                        "id" = "month_all",
                                                                        "time-granularity" = "month",
                                                                         "scenario" = TRUE
                                                                       ),
                                                                   list(
                                                                        "id" = "month_ind",
                                                                        "time-granularity" = "month",
                                                                         "scenario" = FALSE
                                                                       ),
                                                                   list(
                                                                        "id" = "week_all",
                                                                        "time-granularity" = "week",
                                                                         "scenario" = TRUE
                                                                       ),
                                                                   list(
                                                                        "id" = "week_ind",
                                                                        "time-granularity" = "week",
                                                                         "scenario" = FALSE
                                                                       ),
                                                                   list(
                                                                        "id" = "day_all",
                                                                        "time-granularity" = "day",
                                                                         "scenario" = TRUE
                                                                       ),
                                                                   list(
                                                                        "id" = "day_ind",
                                                                        "time-granularity" = "day",
                                                                         "scenario" = FALSE
                                                                       ),
                                                                   list(
                                                                        "id" = "hour_all",
                                                                        "time-granularity" = "hour",
                                                                         "scenario" = TRUE
                                                                       ),
                                                                   list(
                                                                        "id" = "hour_ind",
                                                                        "time-granularity" = "hour",
                                                                         "scenario" = FALSE
                                                                       )
                                                                  )                                                                       
                                   )
                     )
  
  args <- list("timeStep" = "month",
               "mcYears" = list(
                                "scenario" = TRUE,
                                "mcyear_filter" = NULL
                                ),
               "select" = c("production", "NODU")
              )
  view_config_fi <- .get_id_file_to_read(view_config = view_config, args = args)
  
  testthat::expect_true(inherits(x = view_config_fi, what = "list"))
  testthat::expect_equal(length(view_config_fi), 1)
  testthat::expect_true(inherits(x = view_config_fi[[1]], what = "list"))
  testthat::expect_equal(length(view_config_fi[[1]]), 3)
  testthat::expect_equal(names(view_config_fi[[1]]), c("id", "time-granularity", "scenario"))
  testthat::expect_equal(view_config_fi[[1]][["id"]], "month_all")
  testthat::expect_equal(view_config_fi[[1]][["time-granularity"]], "month")
  testthat::expect_true(view_config_fi[[1]][["scenario"]])

  args <- list("timeStep" = "day",
               "mcYears" = list(
                                "scenario" = FALSE,
                                "mcyear_filter" = c(1,2,3)
                                ),
               "select" = c("production", "NODU")
              )
  view_config_fi <- .get_id_file_to_read(view_config = view_config, args = args)
  
  testthat::expect_true(inherits(x = view_config_fi, what = "list"))
  testthat::expect_equal(length(view_config_fi), 1)
  testthat::expect_true(inherits(x = view_config_fi[[1]], what = "list"))
  testthat::expect_equal(length(view_config_fi[[1]]), 3)
  testthat::expect_equal(names(view_config_fi[[1]]), c("id", "time-granularity", "scenario"))
  testthat::expect_equal(view_config_fi[[1]][["id"]], "day_ind")
  testthat::expect_equal(view_config_fi[[1]][["time-granularity"]], "day")
  testthat::expect_false(view_config_fi[[1]][["scenario"]])  
})


test_that("Test the general behaviour of .define_available_metrics_for_view()", {
  
  view_config <- list("view" = list("id" = "view_thermal",
                                    "taxonomy" = "anatres_legacy_taxonomy",
                                    "aggregations-patterns" = list(
                                                                   list(
                                                                        "id" = "year_all",
                                                                        "time-granularity" = "year",
                                                                        "scenario" = TRUE
                                                                       ),
                                                                   list(
                                                                        "id" = "year_ind",
                                                                        "time-granularity" = "year",
                                                                         "scenario" = FALSE
                                                                       ),
                                                                   list(
                                                                        "id" = "month_all",
                                                                        "time-granularity" = "month",
                                                                         "scenario" = TRUE
                                                                       ),
                                                                   list(
                                                                        "id" = "month_ind",
                                                                        "time-granularity" = "month",
                                                                         "scenario" = FALSE
                                                                       )
                                                                  ),
                                    "metrics" = list(
                                                     list("id" = "antares_legacy_thermal_cluster_catalog.metric1"),
                                                     list("id" = "antares_legacy_thermal_cluster_catalog.metric2"),
                                                     list("id" = "antares_legacy_thermal_cluster_catalog.metric3"),
                                                     list("id" = "antares_legacy_thermal_cluster_catalog.metric4"),
                                                     list("id" = "antares_legacy_thermal_cluster_catalog.metric5")
                                                     )                                                                  
                                   )
                     )
  
  met <- .define_available_metrics_for_view(view_config = view_config)
  testthat::expect_true(inherits(x = met, what = "character"))
  testthat::expect_equal(length(view_config[["view"]][["metrics"]]), length(met))
  testthat::expect_equal(met, c("metric1", "metric2", "metric3", "metric4", "metric5"))
})


test_that("Test the general behaviour of .convert_column_breakdown_properties_by_type_view()", {
  
  dt <- data.table("metric_id" = rep("GENERATION", 10),
                   "metric_location" = rep("fr", 10),
                   "breakdown_properties" = c("{(name,fr_thermal_nuclear)}", "{(name,fr_thermal_hard_coal)}",
                                              "{(name,fr_thermal_ccgt)}", "{(name,fr_thermal_ocgt)}",
                                              "{(name,fr_thermal_lignite)}", "{(name,fr_thermal_oil)}",
                                              "{(name,fr_thermal_heavy_oil)}", "{(name,fr_thermal_power_to_heat)}",
                                              "{(name,fr_thermal_gas)}", "{(name,fr_thermal_light_gas)}"
                                              )
                   )
  
  dt_conv <- .convert_column_breakdown_properties_by_type_view(dt = copy(dt), id_view = "thermal")
  testthat::expect_true(inherits(x = dt_conv, what = "data.table"))
  testthat::expect_equal(dim(dt_conv), c(nrow(dt), ncol(dt) + 1))
  testthat::expect_true("cluster" %in% colnames(dt_conv))
  cl <- c("fr_thermal_nuclear", "fr_thermal_hard_coal",
          "fr_thermal_ccgt", "fr_thermal_ocgt",
          "fr_thermal_lignite", "fr_thermal_oil",
          "fr_thermal_heavy_oil", "fr_thermal_power_to_heat",
          "fr_thermal_gas", "fr_thermal_light_gas"
          )
  testthat::expect_equal(dt_conv$cluster, cl)  
})
