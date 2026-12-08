# X

# Habitat Search Weights ----

#' @title Habitat Search Weights
#'
#' @description
#' \describe{
#'   \item{\eqn{w} or `search_weights`}{the search weights for aquatic habitats}
#' }
#' 
#' Habitat search weights are used to model egg laying behaviors by adult 
#' mosquitoes and *heterogeneous* egg laying among patches. This parameter
#' is configured as a [port][xds_info_port] to model habitat dynamics 
#' or effects of larval source management. 
#' 
#' If [habitat multiplicity][habitat_multiplicity] \eqn{(m)} is greater than one, 
#' then \eqn{w} is the search weight for each member of a set of \eqn{m} habitats.
#' 
#' @note Use [setup_habitat_search_weights] for configuration. 
#'
#' @seealso 
#' + [get_habitat_search_weights], [setup_habitat_search_weights] 
#' + [habitat_availability], [egg_laying]
#' @name habitat_search_weights
#' @aliases xds_info_search_weights_habitat
NULL

#' @title Check habitat search weights
#' 
#' @description
#' Check that 
#' + all elements are non-negative
#' + length(search_weights) == nQ
#' 
#' 
#' @param search_weights habitat search weights
#' @param nQ the number of habitats
#' 
#' @seealso [xds_info_egg_laying]
#' @export
check_habitat_search_weights = function(search_weights, nQ){
  stopifnot(is.numeric(search_weights))
  stopifnot(search_weights >= 0)
  stopifnot(length(search_weights) == nQ) 
}

#' @title Change the habitat_search_weights
#' 
#' @description
#' Update the habitat_search_weights for the \eqn{s^{th}} vector species, and
#' trigger updates for the `ML` interface.
#' 
#' @param search_weights habitat search weights
#' @param xds_obj an **`xds`** model object
#' @param s the species index
#'
#' @return an **`xds`** model object
#' 
#' @export
change_habitat_search_weights = function(search_weights, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_habitat_search_weights")) {
    return(.with_xds_log(
      "change_habitat_search_weights", list(search_weights=search_weights, xds_obj=xds_obj, s=s), change_habitat_search_weights
    ))
  }
  check_habitat_search_weights(search_weights, xds_obj$nHabitats)
  xds_obj$L_obj[[s]]$search_weights <- search_weights
  xds_obj$L_obj[[s]]$search_obj <- make_static_obj()
  xds_obj <- update_all_available_water(xds_obj)
  xds_obj <- update_U_matrix(xds_obj)
  return(xds_obj)
}

#' @title Set up habitat search weights
#' 
#' @description The advanced setup function for habitat search weights.
#' 
#' Available methods are:
#' + `as_is` -- user generated
#' + `random` -- generate a random vector (see [make_habitat_search_weights_random])
#'
#' @param name a setup function name
#' @param xds_obj an **`xds`** model object
#' @param s the mosquito species index
#' @param options configuration options
#'
#' @return an **`xds`** model object
#' @seealso [xds_setup], [xds_info_search_weights_habitat]
#' @export
setup_habitat_search_weights = function(name, xds_obj, options = list(), s=1){
  if (!.xds_log_active(xds_obj, "setup_habitat_search_weights")) {
    return(.with_xds_log(
      "setup_habitat_search_weights", list(name=name, xds_obj=xds_obj, options=options, s=s), setup_habitat_search_weights
    ))
  }
  if(is.numeric(name)) class(options) = "as_is"
  if(is.character(name)) class(options) = name
  UseMethod("setup_habitat_search_weights", options)
}

#' @title Set up habitat_search_weights
#'
#' @description If an options list is passed
#' as the first argument, then set 
#' + `HSWname = name$name` 
#' + `options = name`
#' and call `setup_habitat_search_weights(HSWname, xds_obj, options, s)` 
#'
#' @inheritParams setup_habitat_search_weights
#'
#' @return an **`xds`** model object
#' 
#' @keywords internal
#' @export
setup_habitat_search_weights.list = function(name, xds_obj, options=list(), s=1){
  options = name
  HSWname = name$name
  if(is.null(HSWname)) HSWname = "no_setup"
  xds_obj <- setup_habitat_search_weights(HSWname, xds_obj, options, s)
  return(xds_obj)
}


#' @title Set habitat search weights
#' @description The default version called by setup.
#' @inheritParams setup_habitat_search_weights
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_habitat_search_weights.setup = function(name, xds_obj, options = list(), s=1){
  nHabitats <- length(get_habitat_membership(xds_obj))
  wts <- rep(1, nHabitats)
  xds_obj <- change_habitat_search_weights(wts, xds_obj, s)
  return(xds_obj)
}

#' @title Set up no habitat_search_weights 
#' @description Don't change anything.
#' @inheritParams setup_habitat_search_weights
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_habitat_search_weights.no_setup = function(name, xds_obj, options = list(), s=1){
  return(xds_obj)
}

#' @title Set up habitat_search_weights
#' 
#' @description Generate random habitat search weights using
#' [make_habitat_search_weights_random] and apply them using
#' [change_habitat_search_weights].
#' 
#' @inheritParams setup_habitat_search_weights
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_habitat_search_weights.random = function(name, xds_obj, options = list(), s=1){
  habitat_search_weights = make_habitat_search_weights_random(xds_obj$nHabitats, options)
  xds_obj <- change_habitat_search_weights(habitat_search_weights, xds_obj, s)
  return(xds_obj)
}

#' @title Make habitat search weights 
#' 
#' @description Set up a random vector of habitat search weights.
#' 
#' @param nPatches the number of habitats (the argument retains its legacy name)
#' @param options is a set of options that overrides the defaults
#' @param f_rand a random number generator
#' @param p1 argument for f_rand 
#' @param p2 argument for f_rand
#' @return a numeric vector
#' 
#' @seealso [setup_habitat_search_weights]
#' 
#' @export
make_habitat_search_weights_random = function(nPatches, options=list(), f_rand = stats::rlnorm, p1=0, p2=.5) {with(options,{
  habitat_search_weights <- f_rand(nPatches, p1, p2)
  return(habitat_search_weights)
})}

#' @title Set up habitat_search_weights
#' @description 
#' Pass pre-configured habitat_search_weights. If it passes
#' the checks, it replaces the current habitat_search_weights.
#' 
#' If called with `name = "as_is"`, the habitat_search_weights
#' must be at `options$weights`.
#' 
#' @inheritParams setup_habitat_search_weights
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_habitat_search_weights.as_is = function(name, xds_obj, options=list(), s=1){
  
  if(is.list(options)) 
    habitat_search_weights_as_is = options$weights
  if(is.numeric(name))
    habitat_search_weights_as_is = as.vector(name)
  
  xds_obj <- change_habitat_search_weights(habitat_search_weights_as_is, xds_obj, s)
  
  return(xds_obj)
}

#' @title Update habitat search weights
#' @description Port function for the habitat_search_weights, \eqn{w}.
#' Dispatches on `xds_obj$L_obj[[s]]$search_obj`.
#' 
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @param s the species index
#' 
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_habitat_search_weights <- function(t, y, xds_obj, s){
  UseMethod("update_habitat_search_weights", xds_obj$L_obj[[s]]$search_obj)
}

#' @title Update the habitat_search_weights
#' @description The `static` method returns `xds_obj` unmodified.
#' @inheritParams update_habitat_search_weights
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_habitat_search_weights.static <- function(t, y, xds_obj, s) { return(xds_obj) }



#' @title Get availability of habitat search weights
#'
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return a vector 
#' @export
get_habitat_search_weights = function(xds_obj, s=1){
  return(xds_obj$L_obj[[s]]$search_weights)
}
