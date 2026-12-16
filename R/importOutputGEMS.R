
is_GEMS_study <- function(opts) {
  isTRUE(opts[["studyType"]] == "GEMS")
}


define_possible_view <- function() {
  
  return(
    list(
      list("id_view" = "area", "pattern_output" = "area", "pattern_legacy" = NULL),
      list("id_view" = "thermal", "pattern_output" = "thermal", "pattern_legacy" = "details"),
      list("id_view" = "renewable", "pattern_output" = "renewable", "pattern_legacy" = "details-res"),
      list("id_view" = "sts", "pattern_output" = "storage", "pattern_legacy" = "details-STstorage"),
      list("id_view" = "link", "pattern_output" = "link", "pattern_legacy" = NULL)
   )
  )
}


.extract_info_from_metadata_view <- function(id_view) {
  
  metadata_views <- define_possible_view()
  metadata_views_fi <- Filter(function(x) x[["id_view"]] == id_view, metadata_views)
  
  return(
    list(
      "pattern_file" = metadata_views_fi[[1]][["pattern_output"]],
      "pattern_legacy" = metadata_views_fi[[1]][["pattern_legacy"]]
    )
  )
}


.convert_column_breakdown_properties_by_type_view <- function(dt, id_view) {
  
  if (id_view == "area") {
    dt[metric_id == "DTG_BY_TECHNOLOGY", metric_id := toupper(sub(".*,(.*?)\\)\\}", "\\1", breakdown_properties))]
    dt[metric_id == "RES_GENERATION", metric_id := toupper(sub(".*,(.*?)\\)\\}", "\\1", breakdown_properties))]
    dt[, metric_id := mapply(gsub, pattern = "STS_", replacement = toupper(sub(".*,(.*?)\\)\\}", "\\1_", breakdown_properties)), x = metric_id)]
  }
  
  if (id_view %in% c("thermal", "renewable", "sts")) {
    dt[,cluster := sub(pattern = ".*,(.*?)\\)\\}", replacement = "\\1", x = breakdown_properties)]
  }
  
  return(dt)
} 


rename_metric_id_to_legacy <- function(res, type = NULL, id_view = NULL) {
  
  if (!is.null(type)) {
    filtered_variables_names <- .filter_referential_output_column_names_by_type(type_res = type)
  }
  
  if (id_view %in% c("area", "link")) {
    filtered_variables_names <- .filter_referential_output_column_names_by_type_GEMS(id_view = id_view)
  }
  
  if (id_view == "area") {
    res <- .convert_column_breakdown_properties_by_type_view(dt = res, id_view = id_view)
  }
  
  res <- merge(x = res,
               y = filtered_variables_names[,c("GEMS_DISPLAYED_NAME","RPACKAGE_DISPLAYED_NAME")],
               by.x = "metric_id",
               by.y = "GEMS_DISPLAYED_NAME",
               all.x = TRUE
               )
  
  dynamic_cols <- unique(res[is.na(RPACKAGE_DISPLAYED_NAME)]$metric_id)
  res[is.na(RPACKAGE_DISPLAYED_NAME), RPACKAGE_DISPLAYED_NAME := metric_id]
  
  return(
    list(
      "result" = res[,setdiff(colnames(res), "metric_id"), with = FALSE],
      "dynamic_cols" = dynamic_cols
    )
  )
}


.filter_referential_output_column_names_by_type_GEMS <- function(id_view) {
  
  simulation_variables_names_by_support <- read.table(system.file(
    "format_output","GEMS_simulation_variables_names_by_support.csv", package = "antaresRead"
    ),
    sep = ";",
    fileEncoding = "UTF-8",
    header = TRUE
  )

  return(subset(simulation_variables_names_by_support,OUTPUT_TYPE==id_view))
}


#' @importFrom yaml read_yaml
.read_view_input_config_file <- function(id_view, opts) {
  
  view_config_file <- sprintf("view_config_%s.yml", id_view)
  
  return(read_yaml(file = file.path(opts[["simPath"]], "views" ,"input", view_config_file), readLines.warn = FALSE))
}


.match_legacy_argument_timestep <- function(timestep) {
  
  return(
    switch(timestep, 
           hourly = "hour",
           weekly = "week",
           daily = "day", 
           monthly = "month",
           annual = "year"
    )
  )
}


.match_legacy_argument_mcyears <- function(mcyears) {
  
  if (is.null(mcyears)) {
    return(list("scenario" = TRUE, "mcyear_filter" = NULL))
  } else {
    return(list("scenario" = FALSE, "mcyear_filter" = mcyears - 1))
  }
}


.define_available_metrics_for_view <- function(view_config) {
  
  metrics <- view_config[["view"]][["metrics"]]
  metrics <- unlist(metrics, recursive = TRUE, use.names = FALSE)
  metrics_splitted <- strsplit(x = metrics, split = "\\.")
  
  return(sapply(metrics_splitted, "[[", 2))
}


.match_legacy_argument_select <- function(select, view_config, id_view) {
  
  metadata_views <- define_possible_view()
  metadata_views_fi <- Filter(function(x) x[["id_view"]] == id_view, metadata_views)
  pattern_legacy <- metadata_views_fi[[1]][["pattern_legacy"]]
  
  if (id_view %in% c("area", "link")) {
    filtered_variables_names <- .filter_referential_output_column_names_by_type_GEMS(id_view = id_view)
  } else {
    filtered_variables_names <- .filter_referential_output_column_names_by_type(type_res = pattern_legacy)
  }
  available_metrics <- .define_available_metrics_for_view(view_config = view_config)
  available_metrics <- data.frame("metric_id" = available_metrics)
  
  ref_colnames <- merge(x = available_metrics, y = filtered_variables_names, by.x = "metric_id", by.y = "GEMS_DISPLAYED_NAME")
  
  if(is.null(select)) {
    return(ref_colnames$RPACKAGE_DISPLAYED_NAME)
  } else {
    return(ref_colnames[ref_colnames$RPACKAGE_DISPLAYED_NAME %in% select,]$RPACKAGE_DISPLAYED_NAME)
  }
  
}


.match_legacy_arguments <- function(timestep, mcyears, select, view_config, id_view) {
  
  timestep <- .match_legacy_argument_timestep(timestep = timestep)
  select <- .match_legacy_argument_select(select = select, view_config = view_config, id_view = id_view)
  mcyears <- .match_legacy_argument_mcyears(mcyears = mcyears)
  
  return(
    list(
      "timeStep" = timestep,
      "mcYears" = mcyears,
      "select" = select
    )
  )
}


.get_id_file_to_read <- function(view_config, args) {
   
  view_config_agg_pattern <- view_config[["view"]][["aggregations-patterns"]]
  
  view_config_agg_pattern <- Filter(function(x) x[["time-granularity"]] == args[["timeStep"]], view_config_agg_pattern)
  view_config_agg_pattern <- Filter(function(x) x[["scenario"]] == args[["mcYears"]][["scenario"]], view_config_agg_pattern)
  
  return(view_config_agg_pattern)
}


.list_views_output_to_read <- function(view_config, pattern_file, args, opts) {
  
  view_config_fi <- .get_id_file_to_read(view_config = view_config, args = args)
  if (length(view_config_fi) == 1) {
    file_pat <- sapply(view_config_fi,"[[", "id")
    
    regex_file <- lapply(file_pat, function(pat) sprintf("view_%s--%s--.*\\.parquet", pattern_file, pat))
    files_to_read <- list.files(path = file.path(opts[["simPath"]], "views", "output"),
                                pattern = paste0(regex_file, collapse = "|"),
                                full.names = TRUE
                                )
  } else {
    message("No data corresponding to your query.")
    return(NULL)
  }
  
  return(files_to_read)
}


.select_cols_parquet_to_keep <- function(id_view, args) {
  
  mandatory_cols <- c("metric_id", "metric_location", "view_date", "metric_value")
  if (id_view %in% c("sts", "renewable", "thermal", "area")) {
    mandatory_cols <- c(mandatory_cols, "breakdown_properties")
  }
  
  if (args[["mcYears"]][["scenario"]]) {
    return(c(mandatory_cols, "scenario_stat"))
  } else {
    return(c(mandatory_cols, "scenario_id"))
  }
}


.filter_dt_by_location <- function(dt, id_view, location) {
  
  if (id_view == "link") {
    dt[, metric_location := .convert_link_to_legacy(metric_location)]        
  }
  
  if (!is.null(location)) {
    dt <- dt[metric_location %in% location]
  }
  
  return(dt)
}


.filter_dt_by_metric_selection <- function(dt, metric_selection, select, dynamic_cols) {
  
  w_dynamic_cols <- length(dynamic_cols) > 0
  
  if (!is.null(select)) {
    if (w_dynamic_cols) {
      dynamic_cols_sel <- intersect(select, dynamic_cols)
      if (length(dynamic_cols_sel) > 0) {
        metric_selection <- c(metric_selection, dynamic_cols_sel)
      }
    }
  } else {
    if (w_dynamic_cols) {
      metric_selection <- c(metric_selection, dynamic_cols)
    }
  }
  
  if (!is.null(metric_selection) & length(metric_selection) > 0) {
    dt <- dt[RPACKAGE_DISPLAYED_NAME %in% metric_selection]
  }
    
  return(dt)
}


.convert_link_to_legacy <- function(link) {
  
  return(gsub(pattern = "_", replacement = " - ", x = link))
}


#' @importFrom arrow read_parquet
#' @importFrom data.table as.data.table
read_view_parquet_output <- function(file, id_view, args) {
  
  cols_to_keep <- .select_cols_parquet_to_keep(id_view = id_view, args = args)
  df <- arrow::read_parquet(file = file, col_select = cols_to_keep)
  
  return(data.table::as.data.table(df))
}

read_multiple_output_parquet_file <- Vectorize(FUN = read_parquet, SIMPLIFY = FALSE, vectorize.args = c("file"))


#' @importFrom data.table dcast
.apply_dcast_to_res_output <- function(dt) {
  
  lhs_cols <- intersect(c("area", "link", "cluster", "mcYear", "time"), names(dt))

  form <- as.formula(
    paste(paste(lhs_cols, collapse = " + "), "~ RPACKAGE_DISPLAYED_NAME")
  )
  
  dt_wide <- data.table::dcast(data = dt,
                               formula = form,
                               value.var = "metric_value",
                               fun.aggregate = sum
                               )
}


# #' @importFrom lubridate year month day
# addCalendar <- function(res, args) {
  
  # if (args[["timeStep"]] == "day") {
    # res$year <- lubridate::year(res$time)
    # res$month <- lubridate::month(res$time)
    # res$day <- lubridate::day(res$time)
  # }

  # if (args[["timeStep"]] == "month") {
    # res$year <- lubridate::year(res$time)
    # res$month <- lubridate::month(res$time)
  # }  
  
  # if (args[["timeStep"]] == "year") {
    # res$year <- lubridate::year(res$time)
  # }   
  
  # return(res)
# }


sort_dt <- function(dt, id_cols = c("area", "link", "cluster", "mcYear", "time")) {
  
  real_cols <- intersect(id_cols, names(dt))
  setorderv(dt, real_cols)
}


.add_timeId_column_to_dt <- function(dt, timeStep, opts) {
  
  if (timeStep == "annual") {
    timeIds <- 1L
  } else {
    timeRange <- .getTimeId(hourId = c(opts[["timeIdMin"]], opts[["timeIdMax"]]), timeStep = timeStep, opts = opts)
    timeIds <- seq(timeRange[1], timeRange[2])
  }
  
  dt$timeId <- rep(timeIds, nrow(dt) / length(timeIds))
  
  return(dt)
}

.rename_to_legacy_colnames <- function(dt, id_view) {
  
  mandatory_cols <- c("mcYear", "time")
  if (id_view == "link") {
    new <- c("link", mandatory_cols)
  } else {
    new <- c("area", mandatory_cols)
  }
  setnames(dt,
           old = c("metric_location", "scenario_id", "view_date"),
           new = new,
           skip_absent = TRUE
           )
}


#' @importFrom assertthat assert_that
.importOutputGEMS <- function(id_view, location, timeStep, select, mcYears, opts) {
  
  metadata_views <- define_possible_view()
  possible_views <- sapply(metadata_views, "[[", "id_view")
  
  assertthat::assert_that(id_view %in% possible_views, msg = "id_view is not valid")
  assertthat::assert_that(inherits(x = opts, what = "simOptions"))
  assertthat::assert_that(timeStep %in% c("annual", "monthly", "weekly", "daily", "hourly"), msg = "timeStep is not valid")
  assertthat::assert_that(is.null(mcYears) || all(mcYears %in% opts[["mcYears"]]))
  
  dt <- data.table()
  
  info_view <- .extract_info_from_metadata_view(id_view = id_view)
  cat("Extraction des infos de la liste metadata : OK\n")
  
  view_config <- .read_view_input_config_file(id_view = id_view, opts = opts)
  cat("Read view config : OK\n")
  
  args <- .match_legacy_arguments(timestep = timeStep, mcyears = mcYears, select = select, view_config = view_config, id_view = id_view)
  cat("Match legacy arguments : OK\n")
  
  file <- .list_views_output_to_read(view_config = view_config, pattern_file = info_view[["pattern_file"]], args = args, opts = opts) 
  cat("List files to read : OK\n")
  
  if (!is.null(file)) {
    dt <- read_view_parquet_output(file = file, id_view = id_view, args = args)
    cat("Lecture parquet: OK\n")
    
    dt_info <- rename_metric_id_to_legacy(res = dt, type = info_view[["pattern_legacy"]], id_view = id_view)
    dt <- dt_info[["result"]]
    cat("Renommage des variables: OK\n")
    
    dt <- .filter_dt_by_metric_selection(dt = dt,
                                         metric_selection = args[["select"]],
                                         select = select,
                                         dynamic_cols = dt_info[["dynamic_cols"]]
                                         )
    cat("Filtre sur variables: OK\n")
    
    if (!is.null(args[["mcYears"]][["mcyear_filter"]])) {
      dt <- dt[scenario_id %in% args[["mcYears"]][["mcyear_filter"]]]
      dt$scenario_id <- dt$scenario_id + 1 
    } else {
      dt <- dt[scenario_stat == "exp", scenario_stat := ""]
      dt <- dt[scenario_stat != "",`:=`(RPACKAGE_DISPLAYED_NAME = paste0(RPACKAGE_DISPLAYED_NAME, "_", scenario_stat))]
      dt[, scenario_stat := NULL]
    }
    cat("Filtre sur mcYears: OK\n")
    
    dt <- .filter_dt_by_location(dt = dt, id_view = id_view, location = location)
    cat("Filtre sur location: OK\n")
    
    if (id_view %in% c("thermal", "renewable", "sts")) {
      dt <- .convert_column_breakdown_properties_by_type_view(dt = dt, id_view = id_view)
      cat("Calcul de la colonne cluster: OK\n")
    }
    
    .rename_to_legacy_colnames(dt = dt, id_view = id_view)
    cat("Renommage des colonnes: OK\n")
    
    dt <- .apply_dcast_to_res_output(dt = dt)
    cat("Application du dcast: OK\n")
    
    # dt <- addCalendar(res = dt, args = args)
    sort_dt(dt = dt)
    
    dt <- .add_timeId_column_to_dt(dt = dt, timeStep = timeStep, opts = opts)
  }
  
  return(dt)
}
