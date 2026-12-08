# X

#' @title Change shock parameters
#'
#' @description
#' Change parameters for the shock function.
#' @param shock_par parameters for [ramp.func::make_function]
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @export
#' @keywords internal
change_shock = function(shock_par, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_shock")) {
    return(.with_xds_log(
      "change_shock", list(shock_par=shock_par, xds_obj=xds_obj, s=s), change_shock
    ))
  }
  UseMethod("change_shock", xds_obj$forced_by)
}

#' @title Change shock parameters
#'
#' @description
#' Change parameters for the shock function
#' when `forced_by = "none"`.
#' @inheritParams change_shock
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_shock.none = function(shock_par, xds_obj, s=1){
  return(xds_obj)
}

#' @title Change shock parameters
#'
#' @description
#' Change parameters for the shock function
#' when `forced_by = "Lambda"`.
#' @inheritParams change_shock
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_shock.Lambda = function(shock_par, xds_obj, s=1){
  xds_obj$L_obj[[s]]$shock_par <- shock_par
  xds_obj$L_obj[[s]]$F_shock = make_function(shock_par)
  return(xds_obj)
}

#' @title Change shock parameters
#'
#' @description
#' Change parameters for the shock function
#' when `forced_by = "eir"`.
#' @inheritParams change_shock
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_shock.eir = function(shock_par, xds_obj, s=1){
  xds_obj$EIR_obj$shock_par <- shock_par
  xds_obj$EIR_obj$F_shock <- make_function(shock_par)
  return(xds_obj)
}

# X

#' @title Change F_shock
#'
#' @description
#' Change the shock function. The function `F` should have the form
#' \eqn{F(t,V)}. If the variable \eqn{V} is not used, its default value should be set to an empty list.
#'
#' @param F new shock function
#' @param xds_obj an **`xds`** model object
#' @param ix the species index
#'
#' @seealso [F_one]
#'
#' @return an **`xds`** model object
#'
#' @export
change_F_shock = function(F, xds_obj, ix=1){
  if (!.xds_log_active(xds_obj, "change_F_shock")) {
    return(.with_xds_log(
      "change_F_shock", list(F=F, xds_obj=xds_obj, ix=ix), change_F_shock
    ))
  }
  UseMethod("change_F_shock", xds_obj$forced_by)
}

#' @title Change F_shock
#'
#' @description
#' Change the shock function
#' when `forced_by = "none"`.
#'
#' @inheritParams change_F_shock
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_shock.none = function(F, xds_obj, ix=1){
  return(xds_obj)
}

#' @title Change F_shock
#'
#' @description
#' Change the shock function
#' when `forced_by = "Lambda"`.
#'
#' @inheritParams change_F_shock
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_shock.Lambda = function(F, xds_obj, ix=1){
  xds_obj$L_obj[[ix]]$F_shock = F
  return(xds_obj)
}

#' @title Change F_shock
#'
#' @description
#' Change the shock function
#' when `forced_by = "eir"`.
#'
#' @inheritParams change_F_shock
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_shock.eir = function(F, xds_obj, ix=1){
  xds_obj$EIR_obj$F_shock = F
  return(xds_obj)
}


#' @title Change F_shock
#'
#' @description
#' Change the shock function
#' when `forced_by = "kappa"`.
#'
#' @inheritParams change_F_shock
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_shock.kappa = function(F, xds_obj, ix=1){
  xds_obj$XH_obj[[ix]]$F_shock = F
  return(xds_obj)
}


#' @title Change F_shock
#'
#' @description
#' Change the shock function
#' when `forced_by = "MY"`.
#'
#' @inheritParams change_F_shock
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_shock.MY = function(F, xds_obj, ix=1){
  xds_obj$MY_obj[[ix]]$F_shock = F
  return(xds_obj)
}
