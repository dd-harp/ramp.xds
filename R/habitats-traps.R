# X

# Ovitraps ----

#' @title Ovitraps
#'
#' @description
#' Availability of ovitraps.
#'
#' @section Ovitraps:
#' To simulate ovitraps, a port
#' was developed to model the availability
#' of the ovitraps.
#'
#' @name ovitraps
#' @aliases xds_port_ovitraps
NULL

#' @title Check ovitraps
#' 
#' @description
#' Check that 
#' + all elements are non-negative
#' + length(ovitraps) == nPatches
#' 
#' 
#' @param ovitraps ovitrap availability
#' @param nP the number of patches
#' 
#' @seealso [xds_info_aquatic_habitats]
#' @export
check_ovitraps = function(ovitraps, nP){
  stopifnot(is.numeric(ovitraps))
  stopifnot(ovitraps >= 0)
  stopifnot(length(ovitraps) == nP) 
}

#' @title Change ovitrap availability

#' @description
#' Update the ovitraps for the \eqn{s^{th}} vector species.
#' 
#' @param ovitraps ovitrap availability
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return an **`xds`** model object
#' 
#' @export
change_ovitraps = function(ovitraps, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_ovitraps")) {
    return(.with_xds_log(
      "change_ovitraps", list(ovitraps=ovitraps, xds_obj=xds_obj, s=s), change_ovitraps
    ))
  }
  check_ovitraps(ovitraps, xds_obj$nPatches)
  xds_obj$patches$ovitraps[[s]] <- ovitraps
  xds_obj$patches$ovitraps_obj[[s]] <- make_static_obj()
  xds_obj <- update_all_available_water(xds_obj)
  xds_obj <- update_U_matrix(xds_obj)
  return(xds_obj)
}

#' @title Set up ovitraps
#'
#' @param name a setup function name
#' @param xds_obj an **`xds`** model object
#' @param options configuration options
#' @param s the vector species index
#'
#' @return an **`xds`** model object
#'
#' @export
setup_ovitraps = function(name, xds_obj, options = list(), s=1){
  if (!.xds_log_active(xds_obj, "setup_ovitraps")) {
    return(.with_xds_log(
      "setup_ovitraps", list(name=name, xds_obj=xds_obj, options=options, s=s), setup_ovitraps
    ))
  }
  if(is.numeric(name)) class(options) = "as_is"
  if(is.character(name)) class(options) = name
  UseMethod("setup_ovitraps", options)
}

#' @title Set up ovitraps
#'
#' @description If an options list is passed
#' as the first argument, then set 
#' + `OTname = name$name` 
#' + `options = name`
#' and call `setup_ovitraps(OTname, xds_obj, options, s)` 
#'
#' @inheritParams setup_ovitraps
#'
#' @return an **`xds`** model object
#' 
#' @keywords internal
#' @export
setup_ovitraps.list = function(name, xds_obj, options=list(), s=1){
  options = name
  OTname = name$name
  if(is.null(OTname)) OTname = "no_setup"
  xds_obj <- setup_ovitraps(OTname, xds_obj, options, s)
  return(xds_obj)
}

#' @title Set up no ovitraps 
#' @description Don't change anything.
#' @inheritParams setup_ovitraps
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_ovitraps.no_setup = function(name, xds_obj, options = list(), s=1){
  return(xds_obj)
}

#' @title Set up ovitraps
#' 
#' @description Set up random values for ovitrap availability.
#' 
#' @inheritParams setup_ovitraps
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_ovitraps.random = function(name, xds_obj, options = list(), s=1){
  ovitraps = make_ovitraps_random(xds_obj$nPatches, options)
  xds_obj <- change_ovitraps(ovitraps, xds_obj, s)
  return(xds_obj)
}

#' @title Random ovitrap availability
#' 
#' @description Set up a random vector describing ovitrap availability.
#' 
#' @param nPatches is the number of patches
#' @param options is a set of options that overrides the defaults
#' @param f_rand a random number generator
#' @param p1 argument for f_rand 
#' @param p2 argument for f_rand
#' @return a numeric vector
#' @export
make_ovitraps_random = function(nPatches, options=list(), f_rand = stats::rlnorm, p1=0, p2=.5) {with(options,{
  ovitraps <- f_rand(nPatches, p1, p2)
  return(ovitraps)
})}

#' @title Set up ovitraps
#' 
#' @description 
#' Pass pre-configured ovitraps. If they pass
#' the checks, they replace the current ovitraps.
#' 
#' If called with `name = "as_is"`, the ovitraps
#' must be at `options$ovitraps`.
#' 
#' @inheritParams setup_ovitraps
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_ovitraps.as_is = function(name, xds_obj, options=list(), s=1){
  
  if(is.list(options)) 
    ovitraps_as_is = options$ovitraps
  if(is.numeric(name))
    ovitraps_as_is = as.vector(name)
  
  xds_obj <- change_ovitraps(ovitraps_as_is, xds_obj, s)
  
  return(xds_obj)
}


#' @title Update ovitraps 
#' 
#' @description Port function for the ovitraps. 
#' 
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#' 
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_ovitraps <- function(t, y, xds_obj, s){
  UseMethod("update_ovitraps", xds_obj$patches$ovitraps_obj[[s]])
}

#' @title Update ovitraps 
#' @description The `static` method returns `xds_obj` unmodified.
#' @inheritParams update_ovitraps
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_ovitraps.static <- function(t, y, xds_obj, s) { return(xds_obj) }


#' @title Get availability of ovitraps
#'
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return a [numeric] vector of length `nPatches`
#' @export
get_ovitraps = function(xds_obj, s=1){
  return(xds_obj$patches$ovitraps[[s]])
}
