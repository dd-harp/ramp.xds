# X

# Unproductive Aquatic Habitats ----

#' @title Unproductive Aquatic Habitats
#'
#' @description
#' Availability of unproductive aquatic habitats.
#'
#' @section Unproductive Aquatic Habitats:
#' To model egg laying, a port
#' was developed to model the availability
#' of unproductive aquatic habitats: water
#' where mosquitoes
#' lay eggs, but no mature adults ever emerge.
#'
#' @name bad_habitats
#' @aliases xds_port_bad_habitats
NULL



#' @title Check bad habitat availability
#' 
#' @description
#' Check that 
#' + all elements are non-negative
#' + length(bad_habitats) == nPatches
#' 
#' 
#' @param bad_habitats bad habitat availability
#' @param nP the number of patches
#' 
#' @seealso [xds_info_aquatic_habitats]
#' @export
check_bad_habitats = function(bad_habitats, nP){
  stopifnot(is.numeric(bad_habitats))
  stopifnot(bad_habitats >= 0)
  stopifnot(length(bad_habitats) == nP) 
}

#' @title Change the bad_habitats

#' @description
#' Update the bad habitats for the \eqn{s^{th}} vector species, and 
#' trigger updates for the `ML` interface. 
#' 
#' @param bad_habitats bad habitat availability
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return an **`xds`** model object
#' 
#' @export
change_bad_habitats = function(bad_habitats, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_bad_habitats")) {
    return(.with_xds_log(
      "change_bad_habitats", list(bad_habitats=bad_habitats, xds_obj=xds_obj, s=s), change_bad_habitats
    ))
  }
  check_bad_habitats(bad_habitats, xds_obj$nPatches)
  xds_obj$patches$bad_habitats[[s]] <- bad_habitats
  xds_obj$patches$bad_habitats_obj[[s]] <- make_static_obj()
  xds_obj <- update_all_available_water(xds_obj)
  xds_obj <- update_U_matrix(xds_obj)
  return(xds_obj)
}

#' @title Set up bad habitats
#'
#' @param name a setup function name
#' @param xds_obj an **`xds`** model object
#' @param options configuration options
#' @param s the vector species index
#'
#' @return an **`xds`** model object
#'
#' @export
setup_bad_habitats = function(name, xds_obj, options = list(), s=1){
  if (!.xds_log_active(xds_obj, "setup_bad_habitats")) {
    return(.with_xds_log(
      "setup_bad_habitats", list(name=name, xds_obj=xds_obj, options=options, s=s), setup_bad_habitats
    ))
  }
  if(is.numeric(name)) class(options) = "as_is"
  if(is.character(name)) class(options) = name
  UseMethod("setup_bad_habitats", options)
}

#' @title Set up bad habitats
#'
#' @description If an options list is passed
#' as the first argument, then set 
#' + `BHname = name$name` 
#' + `options = name`
#' and call `setup_bad_habitats(BHname, xds_obj, options, s)` 
#'
#' @inheritParams setup_bad_habitats
#'
#' @return an **`xds`** model object
#' 
#' @keywords internal
#' @export
setup_bad_habitats.list = function(name, xds_obj, options=list(), s=1){
  options = name
  BHname = name$name
  if(is.null(BHname)) BHname = "no_setup"
  xds_obj <- setup_bad_habitats(BHname, xds_obj, options, s)
  return(xds_obj)
}

#' @title Set up no bad_habitats 
#' @description Don't change anything.
#' @inheritParams setup_bad_habitats
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_bad_habitats.no_setup = function(name, xds_obj, options = list(), s=1){
  return(xds_obj)
}

#' @title Set up bad habitats
#' 
#' @description Generate random bad habitat availability using
#' [make_bad_habitats_random] and apply it using [change_bad_habitats].
#' 
#' @inheritParams setup_bad_habitats
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_bad_habitats.random = function(name, xds_obj, options = list(), s=1){
  bad_habitats = make_bad_habitats_random(xds_obj$nPatches, options)
  xds_obj <- change_bad_habitats(bad_habitats, xds_obj, s)
  return(xds_obj)
}

#' @title Make random bad habitat availability
#' 
#' @description Set up a random vector.
#' 
#' @param nPatches is the number of patches
#' @param options is a set of options that overrides the defaults
#' @param f_rand a random number generator
#' @param p1 argument for f_rand 
#' @param p2 argument for f_rand
#' @return a numeric vector
#' @export
make_bad_habitats_random = function(nPatches, options=list(), f_rand = stats::rlnorm, p1=0, p2=.5) {with(options,{
  bad_habitats <- f_rand(nPatches, p1, p2)
  return(bad_habitats)
})}

#' @title Set up bad habitats
#' @description 
#' Pass pre-configured bad_habitats. If it passes
#' the checks, it replaces the current bad_habitats.
#' 
#' If called with `name = "as_is"`, the bad_habitats
#' must be at `options$bad_habitats`.
#' 
#' @inheritParams setup_bad_habitats
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_bad_habitats.as_is = function(name, xds_obj, options=list(), s=1){
  
  if(is.list(options)) 
    bad_habitats_as_is = options$bad_habitats
  if(is.numeric(name))
    bad_habitats_as_is = as.vector(name)
  
  xds_obj <- change_bad_habitats(bad_habitats_as_is, xds_obj, s)
  
  return(xds_obj)
}

#' @title Update bad habitat availability
#' 
#' @description Port function for the bad_habitats, \eqn{\Theta}.
#' Dispatches on `class(xds_obj$patches$bad_habitats_obj[[s]])`.
#' 
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#' 
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_bad_habitats <- function(t, y, xds_obj, s){
  UseMethod("update_bad_habitats", xds_obj$patches$bad_habitats_obj[[s]])
}

#' @title Update bad habitat availability
#' @description The `static` method returns `xds_obj` unmodified.
#' @inheritParams update_bad_habitats
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_bad_habitats.static <- function(t, y, xds_obj, s) { return(xds_obj) }


#' @title Get bad habitat availability
#'
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return a [numeric] vector of length `nPatches`
#' @export
get_bad_habitats = function(xds_obj, s=1){
  return(xds_obj$patches$bad_habitats[[s]])
}
