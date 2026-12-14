# X

#' @title Change trend parameters
#'
#' @description
#' Change parameters for the trend function.
#'
#' @param X a named list of trend parameter updates in model units
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @details
#' Retrieves the current parameter object with [get_trend], updates it with
#' [ramp.func::change_function_par], then installs it and rebuilds `F_trend`.
#' `s` selects the model component, not nodes within the parameter object.
#' For spline families, updates may contain `yy` and `c`; `tt` remains fixed.
#' Use [change_spline] to replace interpolation points, including `tt`.
#' With `forced_by = "none"`, the model is returned unchanged.
#'
#' @return an **`xds`** model object
#'
#' @export
#' @keywords internal
change_trend = function(X, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_trend")) {
    return(.with_xds_log(
      "change_trend", list(X=X, xds_obj=xds_obj, s=s), change_trend
    ))
  }
  if(inherits(xds_obj$forced_by, "none")) return(xds_obj)
  F_obj <- get_trend(xds_obj, s=s)
  F_obj <- ramp.func::change_function_par(X, F_obj)
  .install_trend_par(F_obj, xds_obj, s)
}

.install_trend_par = function(F_obj, xds_obj, s=1){
  UseMethod(".install_trend_par", xds_obj$forced_by)
}

.install_trend_par.Lambda = function(F_obj, xds_obj, s=1){
  F <- make_function(F_obj)
  xds_obj$L_obj[[s]]$trend_par <- F_obj
  xds_obj$L_obj[[s]]$F_trend <- F
  xds_obj
}

.install_trend_par.eir = function(F_obj, xds_obj, s=1){
  F <- make_function(F_obj)
  xds_obj$EIR_obj$trend_par <- F_obj
  xds_obj$EIR_obj$F_trend <- F
  xds_obj
}

#' @title Change spline interpolation points
#'
#' @description
#' Change the interpolation points for a spline function.
#'
#' @param X new interpolation points, as a list
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return an **`xds`** model object
#'
#' @export
#' @keywords internal
change_spline = function(X, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_spline")) {
    return(.with_xds_log(
      "change_spline", list(X=X, xds_obj=xds_obj, s=s), change_spline
    ))
  }
  UseMethod("change_spline", xds_obj$forced_by)
}

#' @title Change spline interpolation points
#'
#' @description
#' Change the interpolation points for a spline function
#' when `forced_by = "none"`.
#'
#' @inheritParams change_spline
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_spline.none = function(X, xds_obj, s=1){
  return(xds_obj)
}

#' @title Change spline interpolation points
#'
#' @description
#' Change the interpolation points for a spline function
#' when `forced_by = "Lambda"`.
#'
#' @inheritParams change_spline
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_spline.Lambda = function(X, xds_obj, s=1){
  xds_obj$L_obj[[s]]$trend_par$yy = X$yy
  xds_obj$L_obj[[s]]$trend_par$tt = X$tt
  xds_obj$L_obj[[s]]$F_trend = make_function(xds_obj$L_obj[[s]]$trend_par)
  return(xds_obj)
}

#' @title Change spline interpolation points
#'
#' @description
#' Change the interpolation points for a spline function
#' when `forced_by = "eir"`.
#'
#' @inheritParams change_spline
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_spline.eir = function(X, xds_obj, s=1){
  xds_obj$EIR_obj$trend_par$yy = X$yy
  xds_obj$EIR_obj$trend_par$tt = X$tt
  xds_obj$EIR_obj$F_trend <- make_function(xds_obj$EIR_obj$trend_par)
  return(xds_obj)
}

#' @title Change y values for spline interpolation points
#'
#' @description
#' Set new \eqn{y}-values for the spline interpolating points
#' and update `F_trend`.
#'
#' @param yy new y values for the interpolation points
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return an **`xds`** model object
#'
#' @export
#' @keywords internal
change_spline_y = function(yy, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_spline_y")) {
    return(.with_xds_log(
      "change_spline_y", list(yy=yy, xds_obj=xds_obj, s=s), change_spline_y
    ))
  }
  UseMethod("change_spline_y", xds_obj$forced_by)
}

#' @title Change y values for spline interpolation points
#'
#' @description
#' Set new \eqn{y}-values for the spline interpolating points
#' and update `F_trend`
#' when `forced_by = "none"`.
#'
#' @inheritParams change_spline_y
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_spline_y.none = function(yy, xds_obj, s=1){
  return(xds_obj)
}

#' @title Change y values for spline interpolation points
#'
#' @description
#' Set new \eqn{y}-values for the spline interpolating points
#' and update `F_trend`
#' when `forced_by = "Lambda"`.
#'
#' @inheritParams change_spline_y
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_spline_y.Lambda = function(yy, xds_obj, s=1){
  stopifnot(length(yy) == length(xds_obj$L_obj[[s]]$trend_par$tt))
  xds_obj$L_obj[[s]]$trend_par$yy = yy
  xds_obj$L_obj[[s]]$F_trend = make_function(xds_obj$L_obj[[s]]$trend_par)
  return(xds_obj)
}

#' @title Change y values for spline interpolation points
#'
#' @description
#' Set new \eqn{y}-values for the spline interpolating points
#' and update `F_trend`
#' when `forced_by = "eir"`.
#'
#' @inheritParams change_spline_y
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_spline_y.eir = function(yy, xds_obj, s=1){
  stopifnot(length(yy) == length(xds_obj$EIR_obj$trend_par$tt))
  xds_obj$EIR_obj$trend_par$yy = yy
  xds_obj$EIR_obj$F_trend <- make_function(xds_obj$EIR_obj$trend_par)
  return(xds_obj)
}

# X

#' @title Change F_trend
#'
#' @description
#' Change the trend function. The function `F` should have the form
#' \eqn{F(t,V)}. If the variable \eqn{V} is not used, its default value should be set to an empty list.
#'
#' @param F new trend function
#' @param xds_obj an **`xds`** model object
#' @param ix the species index
#'
#' @seealso [F_one]
#'
#' @return an **`xds`** model object
#'
#' @export
change_F_trend = function(F, xds_obj, ix=1){
  if (!.xds_log_active(xds_obj, "change_F_trend")) {
    return(.with_xds_log(
      "change_F_trend", list(F=F, xds_obj=xds_obj, ix=ix), change_F_trend
    ))
  }
  UseMethod("change_F_trend", xds_obj$forced_by)
}

#' @title Change F_trend
#'
#' @description
#' Change the trend function
#' when `forced_by = "none"`.
#'
#' @inheritParams change_F_trend
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_trend.none = function(F, xds_obj, ix=1){
  return(xds_obj)
}

#' @title Change F_trend
#'
#' @description
#' Change the trend function
#' when `forced_by = "Lambda"`.
#'
#' @inheritParams change_F_trend
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_trend.Lambda = function(F, xds_obj, ix=1){
  xds_obj$L_obj[[ix]]$F_trend = F
  return(xds_obj)
}

#' @title Change F_trend
#'
#' @description
#' Change the trend function
#' when `forced_by = "eir"`.
#'
#' @inheritParams change_F_trend
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_trend.eir = function(F, xds_obj, ix=1){
  xds_obj$EIR_obj$F_trend = F
  return(xds_obj)
}


#' @title Change F_trend
#'
#' @description
#' Change the trend function
#' when `forced_by = "kappa"`.
#'
#' @inheritParams change_F_trend
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_trend.kappa = function(F, xds_obj, ix=1){
  xds_obj$XH_obj[[ix]]$F_trend = F
  return(xds_obj)
}


#' @title Change F_trend
#'
#' @description
#' Change the trend function
#' when `forced_by = "MY"`.
#'
#' @inheritParams change_F_trend
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_trend.MY = function(F, xds_obj, ix=1){
  xds_obj$MY_obj[[ix]]$F_trend = F
  return(xds_obj)
}
