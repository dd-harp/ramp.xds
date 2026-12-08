# X


# Visitor Availability ----

#' @title Visitor Availability
#' 
#' @description
#' 
#' \describe{
#'   \item{`visitors` or \eqn{W_V}}{the availability of non-resident humans in each patch}
#' }
#'
#' Visitor availability contributes to total availability for searching mosquitoes,
#' alongside resident hosts, other blood hosts, and blood traps. In transmission,
#' it is used with resident-host availability to compute the local fraction.
#'
#' @note Use [setup_visitors] to modify visitor availability.
#'
#' @seealso [setup_visitors], [get_visitors],
#'   [update_visitors], [visitor_infectiousness], [available_blood_hosts],
#'   [blood_feeding], [xds_info_transmission], [xds_info_local_fraction],
#'   [malaria_importation]
#'
#' @name visitor_availability
#' @aliases xds_info_visitors
NULL


#' @title Check visitors
#' 
#' @description
#' Check that 
#' + all elements are non-negative
#' + `length(visitors) == nP`
#' 
#' 
#' @param visitors the availability of visitors
#' @param nP the number of patches
#' 
#' @seealso [visitor_availability], [change_visitors], [setup_visitors]
#' @export
check_visitors = function(visitors, nP){
  stopifnot(is.numeric(visitors))
  stopifnot(visitors >= 0)
  stopifnot(length(visitors) == nP) 
}

#' @title Change the visitors

#' @description
#' Validate the `visitors` vector, set it as a static port value for the
#' \eqn{s^{th}} vector species, and update the local fraction and transmission
#' terms.
#'
#' @note Visitor availability is a [port][xds_info_port]. Use [setup_visitors]
#'   to modify `visitors`.
#' 
#' @param visitors the availability of visitors
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#' @seealso [visitor_availability], [check_visitors], [setup_visitors],
#'   [get_visitors],
#'   [malaria_importation]
#'
#' @return an **`xds`** model object
#' 
#' @export
change_visitors = function(visitors, xds_obj, s=1){
  if (!.xds_log_active(xds_obj, "change_visitors")) {
    return(.with_xds_log(
      "change_visitors", list(visitors=visitors, xds_obj=xds_obj, s=s), change_visitors
    ))
  }
  check_visitors(visitors, xds_obj$nPatches)
  xds_obj$patches$visitors[[s]] <- visitors
  xds_obj$patches$visitors_obj[[s]] <- make_static_obj()
  y <- get_inits(xds_obj, flatten=TRUE)
  xds_obj <- compute_local_frac(xds_obj)
  xds_obj <- compute_beta(0, y, xds_obj)
  xds_obj <- compute_EIR(0, y, xds_obj)
  xds_obj <- compute_kappa(0, y, xds_obj)
  return(xds_obj)
}

#' @title Set up visitors
#'
#' @inherit visitor_availability description
#' @note Visitor availability is stored in `xds_obj$patches$visitors[[s]]`.
#'   Setup methods call [change_visitors] to validate the value and update the
#'   static port values. This change function is intended for use by setup
#'   methods, not for direct use.
#' @param name a numeric vector, a setup function name, or an options list
#' @param xds_obj an **`xds`** model object
#' @param options configuration options
#' @param s the vector species index
#'
#' @return an **`xds`** model object
#' @seealso [visitor_availability], [get_visitors], [change_visitors],
#'   [malaria_importation], [update_visitors]
#'
#' @section Setup methods:
#' + `as_is` uses a supplied visitor availability vector.
#' + `random` generates a random visitor availability vector for each patch.
#'
#' @export
setup_visitors = function(name, xds_obj, options = list(), s=1){
  if (!.xds_log_active(xds_obj, "setup_visitors")) {
    return(.with_xds_log(
      "setup_visitors", list(name=name, xds_obj=xds_obj, options=options, s=s), setup_visitors
    ))
  }
  if(is.numeric(name)) class(options) = "as_is"
  if(is.character(name)) class(options) = name
  UseMethod("setup_visitors", options)
}

#' @title Set up visitors
#'
#' @details Set up visitors using an options list.
#'
#' @note If an options list is passed
#' as the first argument, then set 
#' + `Vname = name$name` 
#' + `options = name`
#' and call `setup_visitors(Vname, xds_obj, options, s)`.
#'
#' @inherit setup_visitors description params seealso
#'
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_visitors.list = function(name, xds_obj, options=list(), s=1){
  options = name
  Vname = name$name
  if(is.null(Vname)) Vname = "no_setup"
  xds_obj <- setup_visitors(Vname, xds_obj, options, s)
  return(xds_obj)
}

#' @title Set up no visitors 
#' @details Don't change anything.
#' @inherit setup_visitors description params seealso
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_visitors.no_setup = function(name, xds_obj, options = list(), s=1){
  return(xds_obj)
}

#' @title Set up visitors
#' 
#' @details Implements the "random" case for [setup_visitors]. See [make_visitors_random].
#' 
#' @inherit setup_visitors description params seealso
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_visitors.random = function(name, xds_obj, options = list(), s=1){
  visitors = make_visitors_random(xds_obj$nPatches, options)
  xds_obj <- change_visitors(visitors, xds_obj, s)
  return(xds_obj)
}

#' @title Make visitors 
#' 
#' @description Set up a random vector.
#' 
#' @param nPatches is the number of patches
#' @param options is a set of options that overrides the defaults
#' @param f_rand a random number generator
#' @param p1 argument for f_rand 
#' @param p2 argument for f_rand
#' @return a [vector]
#' @export
make_visitors_random = function(nPatches, options=list(), f_rand = stats::rlnorm, p1=0, p2=.5) {with(options,{
  visitors <- f_rand(nPatches, p1, p2)
  return(visitors)
})}

#' @title Set up visitors
#' @details
#' Pass pre-configured visitors. If it passes
#' the checks, it replaces the current visitors.
#' 
#' If called with `name = "as_is"`, the visitors
#' must be at `options$visitors_asis`.
#' 
#' @inherit setup_visitors description params seealso
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_visitors.as_is = function(name, xds_obj, options=list(), s=1){
  
  if(is.list(options)) 
    visitors_as_is = options$visitors_asis
  if(is.numeric(name))
    visitors_as_is = as.vector(name)
  
  xds_obj <- change_visitors(visitors_as_is, xds_obj, s)
  
  return(xds_obj)
}

#' @title Update visitors
#' 
#' @description Port function to compute the availability of visitors.
#' @seealso [visitor_availability], [importation_dynamics]
#' 
#' @param t time
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#' 
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_visitors <- function(t, xds_obj, s){
  UseMethod("update_visitors",  xds_obj$patches$visitors_obj[[s]])
}

#' @title Update visitors
#' @description The `static` method returns `xds_obj` unmodified.
#' @inheritParams update_visitors
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_visitors.static <- function(t, xds_obj, s) { return(xds_obj) }

#' @title Get availability of visitors
#'
#' @seealso [visitor_availability], [setup_visitors], [change_visitors],
#'   [malaria_importation]
#' @note Visitor availability is stored in `xds_obj$patches$visitors[[s]]`.
#'
#' @param xds_obj an **`xds`** model object
#' @param s the vector species index
#'
#' @return a [vector]
#' @export
get_visitors = function(xds_obj, s=1){
  return(xds_obj$patches$visitors[[s]])
}
