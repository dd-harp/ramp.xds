.append_xds_log_at <- function(log, path, entry) {
  if (length(path) == 0L) {
    return(c(log, list(entry)))
  }

  index <- path[[1]]
  parent <- log[[index]]
  if (is.null(parent$calls)) {
    parent$calls <- list()
  }
  parent$calls <- .append_xds_log_at(parent$calls, path[-1], entry)
  log[[index]] <- parent
  log
}

.record_xds_log <- function(xds_obj, name, arguments, options=NULL, time=Sys.time()) {
  if (is.null(xds_obj$log)) {
    xds_obj$log <- list()
  }

  entry <- list(name=name, time=time, arguments=arguments)
  if (!missing(options)) {
    entry["options"] <- list(options)
  }
  entry$calls <- list()

  path <- xds_obj$.log_context
  if (is.null(path)) {
    path <- integer()
  }
  xds_obj$log <- .append_xds_log_at(xds_obj$log, path, entry)
  xds_obj
}

.start_xds_log <- function(xds_obj, name, arguments, time=Sys.time(), options=NULL) {
  path <- xds_obj$.log_context
  if (is.null(path)) {
    path <- integer()
  }
  entries <- xds_obj$log
  for (index in path) {
    entries <- entries[[index]]$calls
  }
  if (missing(options)) {
    xds_obj <- .record_xds_log(xds_obj, name, arguments, time=time)
  } else {
    xds_obj <- .record_xds_log(xds_obj, name, arguments, options=options, time=time)
  }
  xds_obj$.log_context <- c(path, length(entries) + 1L)
  xds_obj
}

.finish_xds_log <- function(xds_obj, context=NULL) {
  xds_obj$.log_context <- context
  xds_obj
}

.xds_log_active <- function(xds_obj, name) {
  parent <- NULL
  entries <- xds_obj$log
  for (index in xds_obj$.log_context) {
    parent <- entries[[index]]
    entries <- parent$calls
  }
  !is.null(parent) && identical(parent$name, name)
}

.with_xds_log <- function(name, arguments, operation) {
  xds_obj <- arguments$xds_obj
  context <- xds_obj$.log_context
  logged_arguments <- arguments
  logged_arguments$xds_obj <- NULL
  logged_arguments$options <- NULL
  if ("options" %in% names(arguments)) {
    xds_obj <- .start_xds_log(
      xds_obj, name, logged_arguments, options=arguments$options
    )
  } else {
    xds_obj <- .start_xds_log(xds_obj, name, logged_arguments)
  }
  arguments$xds_obj <- xds_obj
  # Re-enter the original function so S3 discovery and dispatch stay intact.
  result <- do.call(operation, arguments, quote=TRUE)
  .finish_xds_log(result, context)
}

.xds_logged_operations <- c(
  "set_fqZ_accumulation",
  "setup_L_obj", "setup_MY_obj", "setup_XH_obj", "setup_V_obj",
  "change_L_pars", "change_MY_pars", "change_XH_pars", "change_V_pars",
  "change_psi", "change_phi", "change_xi", "change_theta",
  "change_eip", "change_f", "change_g", "change_mu", "change_nu",
  "change_q", "change_sigma",
  "setup_eip", "setup_f", "setup_g", "setup_mu", "setup_nu",
  "setup_q", "setup_sigma",
  "setup_F_eip", "setup_F_f", "setup_F_g", "setup_F_mu", "setup_F_nu",
  "setup_F_q", "setup_F_sigma", "setup_F_circadian",
  "change_K_matrix", "setup_K_matrix",
  "change_habitat_multiplicity",
  "change_habitat_search_weights", "setup_habitat_search_weights",
  "change_blood_search_weights", "setup_blood_search_weights",
  "change_bad_habitats", "setup_bad_habitats",
  "change_ovitraps", "setup_ovitraps",
  "change_other_blood_hosts", "setup_other_blood_hosts",
  "change_blood_traps", "setup_blood_traps",
  "change_births", "setup_births", "change_deaths", "setup_deaths",
  "change_time_away", "setup_time_away",
  "change_timespent_matrix", "setup_timespent",
  "change_travel_eir", "setup_travel_eir",
  "change_visitors", "setup_visitors",
  "change_vis_kappa", "setup_vis_kappa",
  "setup_exposure", "setup_mass_treatment", "setup_season",
  "change_mean_forcing", "change_season", "change_F_season",
  "change_trend", "change_spline", "change_spline_y", "change_F_trend",
  "change_shock", "change_F_shock", "change_age", "change_F_age"
)
