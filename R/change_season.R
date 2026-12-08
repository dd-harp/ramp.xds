# X

#' @title Change season parameters
#'
#' @description
#' Change parameters for the seasonality function.
#'
#' @param X a list with new parameters for bottom, phase, and pw
#' @param xds_obj an **`xds`** model object
#' @param ix the vector species index
#'
#' @return an **`xds`** model object
#'
#' @export
#' @keywords internal
change_season = function(X, xds_obj, ix=1){
  if (!.xds_log_active(xds_obj, "change_season")) {
    return(.with_xds_log(
      "change_season", list(X=X, xds_obj=xds_obj, ix=ix), change_season
    ))
  }
  UseMethod("change_season", xds_obj$forced_by)
}

#' @title Change season parameters
#'
#' @description
#' Change parameters for the seasonality function
#' when `forced_by = "none"`.
#'
#' @inheritParams change_season
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_season.none = function(X, xds_obj, ix=1){
  return(xds_obj)
}

#' @title Change season parameters
#'
#' @description
#' Change parameters for the seasonality function
#' when `forced_by = "Lambda"`.
#' @inheritParams change_season
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_season.Lambda = function(X, xds_obj, ix=1){
  with(xds_obj$L_obj[[ix]]$season_par,
    with(X,{
      xds_obj$L_obj[[ix]]$season_par$pw = pw
      xds_obj$L_obj[[ix]]$season_par$bottom = bottom
      xds_obj$L_obj[[ix]]$season_par$phase = phase
      xds_obj$L_obj[[ix]]$F_season = make_function(xds_obj$L_obj[[ix]]$season_par)
  return(xds_obj)
}))}

#' @title Change season parameters
#'
#' @description
#' Change parameters for the seasonality function
#' when `forced_by = "eir"`.
#'
#' @inheritParams change_season
#'
#' @importFrom ramp.func make_function
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_season.eir = function(X, xds_obj, ix=1){
  with(xds_obj$EIR_obj$season_par,
       with(X,{
         xds_obj$EIR_obj$season_par$pw = pw
         xds_obj$EIR_obj$season_par$bottom = bottom
         xds_obj$EIR_obj$season_par$phase = phase
         xds_obj$EIR_obj$F_season = make_function(xds_obj$EIR_obj$season_par)
         return(xds_obj)
}))}

# X

#' @title Change F_season
#'
#' @description
#' Change the seasonality function. The function `F` should have the form
#' \eqn{F(t,V)}. If the variable \eqn{V} is not used, its default value should be set to an empty list.
#'
#' @param F a seasonal pattern function
#' @param xds_obj an **`xds`** model object
#' @param ix the species index
#'
#' @seealso [F_one]
#'
#' @return an **`xds`** model object
#'
#' @export
change_F_season = function(F, xds_obj, ix=1){
  if (!.xds_log_active(xds_obj, "change_F_season")) {
    return(.with_xds_log(
      "change_F_season", list(F=F, xds_obj=xds_obj, ix=ix), change_F_season
    ))
  }
  UseMethod("change_F_season", xds_obj$forced_by)
}

#' @title Change F_season
#'
#' @description
#' Change the seasonality function
#' when `forced_by = "none"`.
#'
#' @inheritParams change_F_season
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_season.none = function(F, xds_obj, ix=1){
  return(xds_obj)
}

#' @title Change F_season
#'
#' @description
#' Change the seasonality function
#' when `forced_by = "Lambda"`.
#'
#' @inheritParams change_F_season
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_season.Lambda = function(F, xds_obj, ix=1){
  xds_obj$L_obj[[ix]]$F_season = F
  return(xds_obj)
}

#' @title Change F_season
#'
#' @description
#' Change the seasonality function
#' when `forced_by = "eir"`.
#'
#' @inheritParams change_F_season
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_season.eir = function(F, xds_obj, ix=1){
  xds_obj$EIR_obj$F_season = F
  return(xds_obj)
}



#' @title Change F_season
#'
#' @description
#' Change the season function
#' when `forced_by = "kappa"`.
#'
#' @inheritParams change_F_season
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_season.kappa = function(F, xds_obj, ix=1){
  xds_obj$XH_obj[[ix]]$F_season = F
  return(xds_obj)
}


#' @title Change F_season
#'
#' @description
#' Change the season function
#' when `forced_by = "MY"`.
#'
#' @inheritParams change_F_season
#'
#' @return an **`xds`** model object
#'
#' @keywords internal
#' @export
change_F_season.MY = function(F, xds_obj, ix=1){
  xds_obj$MY_obj[[ix]]$F_season = F
  return(xds_obj)
}
