# X

#' @title Set up seasonal forcing
#'
#' @description
#' Set up seasonal forcing.
#'
#' @param X a seasonality function object
#' @param xds_obj an **`xds`** model object
#' @param ix the species index
#'
#' @return an **`xds`** model object
#'
#' @export
#' @keywords internal
setup_season = function(X, xds_obj, ix=1){
  if (!.xds_log_active(xds_obj, "setup_season")) {
    return(.with_xds_log(
      "setup_season", list(X=X, xds_obj=xds_obj, ix=ix), setup_season
    ))
  }
  UseMethod("setup_season", xds_obj$forced_by)
}

#' @title Set up seasonal forcing
#'
#' @description Set up season for the no-forcing case.
#'
#' @inheritParams setup_season
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
setup_season.none = function(X, xds_obj, ix=1){
  return(xds_obj)
}

#' @title Set up seasonal forcing
#'
#' @description
#' Change parameters for the seasonality function
#' when `forced_by = "Lambda"`.
#' @inheritParams setup_season
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
setup_season.Lambda = function(X, xds_obj, ix=1){
  xds_obj$L_obj[[ix]]$season_par <- X
  xds_obj$L_obj[[ix]]$F_season = make_function(X)
  return(xds_obj)
}

#' @title Set up seasonal forcing
#'
#' @description
#' Change parameters for the seasonality function
#' when `forced_by = "eir"`.
#' @inheritParams setup_season
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
setup_season.eir = function(X, xds_obj, ix=1){
  xds_obj$EIR_obj$season_par <- X
  xds_obj$EIR_obj$F_season <- make_function(X)
  return(xds_obj)
}
