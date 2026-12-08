# Habitat Multiplicity ----

#' @title Habitat Multiplicity
#'
#' @description
#' 
#' \describe{
#'   \item{\eqn{m} or `m_hab`}{habitat multiplicity --- the number of aquatic habitats in each habitat class}
#' }
#' 
#' In systems where a large number of aquatic habitats are 
#' essentially identical, the number of dependent variables
#' can be reduced by
#' setting \eqn{m>1}, in which case:
#' + each system of equations describing immature mosquito dynamics in aquatic habitats represents a *class* of habitats
#' + `nHabitats` \eqn{(N_q)} is the number of habitat classes; the actual number of habitats 
#' is \eqn{\sum m}. 
#' For more details, see [habitat_availability]
#' 
#' @note Habitat multiplicity is a static feature of a model. It can be set
#' in two ways: 
#' + During [basic setup][xds_basic_setup], it can be configured by passing 
#' `habitat_multiplicity`, a vector of positive integers with the same length 
#' as `habitat_membership`. 
#' + it can be changed after
#' basic setup using [change_habitat_multiplicity].
#'
#' @seealso 
#' + [get_habitat_multiplicity], [check_habitat_multiplicity],
#' [change_habitat_multiplicity]
#' + [habitat_search_weights], [habitat_availability]
#' + [emerging_adults], [egg_laying]
#' @name habitat_multiplicity
NULL

#' @title Get habitat multiplicity
#' @description Return the number of habitats replicated by habitat model. 
#' 
#' @param xds_obj an **`xds`** model object
#' @return a positive integer vector of length `nHabitats`
#' @export
get_habitat_multiplicity <- function(xds_obj){
  return(xds_obj$habitats$habitat_multiplicity) 
}

#' @title Check habitat multiplicity
#'
#' @description Check that habitat multiplicity contains finite positive
#' integers and has length one or `nHabitats`.
#'
#' @param habitat_multiplicity the number of habitat replicates
#' @param nHabitats the number of modeled habitats
#' @return No return value; an error is raised for invalid input.
#' @seealso [habitat_multiplicity]
#' @keywords internal
#' @export
check_habitat_multiplicity = function(habitat_multiplicity, nHabitats){
  stopifnot(is.numeric(habitat_multiplicity))
  stopifnot(all(is.finite(habitat_multiplicity)))
  stopifnot(all(habitat_multiplicity > 0))
  stopifnot(all(habitat_multiplicity == floor(habitat_multiplicity)))
  stopifnot(all(habitat_multiplicity <= .Machine$integer.max))
  stopifnot(length(habitat_multiplicity) == nHabitats)
}

#' @title Change habitat multiplicity
#'
#' @description Update habitat multiplicity for all vector species.
#' Refresh habitat availability and the egg laying matrices.
#' A scalar is repeated for all modeled habitats.
#'
#' @param habitat_multiplicity the number of habitat replicates
#' @param xds_obj an **`xds`** model object
#' @return an **`xds`** model object
#' @seealso [habitat_multiplicity], [get_habitat_multiplicity]
#' @export
change_habitat_multiplicity = function(habitat_multiplicity, xds_obj){
  if (!.xds_log_active(xds_obj, "change_habitat_multiplicity")) {
    return(.with_xds_log(
      "change_habitat_multiplicity",
      list(habitat_multiplicity=habitat_multiplicity, xds_obj=xds_obj),
      change_habitat_multiplicity
    ))
  }
  check_habitat_multiplicity(habitat_multiplicity, xds_obj$nHabitats)
  xds_obj$habitats$habitat_multiplicity = habitat_multiplicity
  xds_obj <- update_all_available_water(xds_obj)
  xds_obj <- update_U_matrix(xds_obj)
  return(xds_obj)
}