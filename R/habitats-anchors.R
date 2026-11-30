# X 

# Aquatic Habitats ----

#' @title Aquatic Habitats
#'
#' @description
#'
#' Aquatic habitats are distributed among patches on a landscape.
#'\describe{
#'   \item{`membership`}{the [habitat vector][habitat_vector]}
#'   \item{`nHabitats`}{the number of habitats (`length(membership)`) }
#'   \item{`search_weights` or \eqn{w}}{a vector: a search weight for each aquatic habitat}
#' }
#'
#' @inheritSection habitat_vector Habitat Vector
#'
#' @inheritSection habitat_matrix Habitat Matrix
#'
#' @inheritSection bad_habitats Unproductive Aquatic Habitats
#'
#' @inheritSection ovitraps Ovitraps
#'
#' @inheritSection egg_laying Egg Laying
#'
#'
#' @name xds_info_aquatic_habitats
NULL

# The habitat vector ----

#' @title The habitat vector
#'
#' @description
#'
#' Each aquatic habitat is located in a patch.
#'
#' The habitat vector is passed to a basic setup function
#' through the argument `membership`.
#'
#' + `membership` is a vector of positive integers
#' + `nHabitats <- length(membership)`
#'
#' @note Information
#' about patch locations is stored in the
#' *habitat vector.*
#'
#' @section Habitat Vector:
#'
#' A habitat vector \eqn{(V)} indexes
#' the patches where each aquatic habitat can be found.
#'
#' If the \eqn{i^{th}}
#' habitat is located in the \eqn{j^{th}} patch, then \eqn{V_i = j.}
#'
#' @seealso [xds_basic_setup], [habitat_matrix]
#'
#' @name habitat_vector
NULL

# The habitat matrix ----

#' @title The habitat matrix
#'
#' @description
#' \describe{
#'   \item{\eqn{\mathbf N}}{the habitat matrix}
#' }
#'
#' @section Habitat Matrix:
#'
#' The habitat matrix \eqn{(\mathbf N)} is an `nPatches`\eqn{\times}`nHabitats` matrix
#' that is constructed from the [habitat_vector].
#'
#' If the \eqn{i^{th}} habitat is in the \eqn{j^{th}} patch, then
#' \eqn{{N}_{j,i}=1.} Otherwise, \eqn{{N}_{j,i}=0.}
#'
#' If \eqn{x} is any vector describing a quantity in
#' habitats (*i.e.*, \eqn{\left|x\right|=}`nHabitats`), then
#' \deqn{X=\mathbf{N}\cdot x} is a vector that has summed \eqn{x}
#' by patch, and \eqn{\left|X\right|=}`nPatches`.
#'
#' @seealso [habitat_vector], [make_habitat_matrix], [habitat_availability]
#'
#' @name habitat_matrix
NULL

# Available habitats ----

#' @title Available habitats
#'
#' @description
#'
#' \describe{
#'   \item{\eqn{w}}{habitat search weights}
#'   \item{\eqn{Q}}{habitat availability}
#' }
#'
#' @section Habitat Availability:
#'
#' Egg laying by adult mosquitoes was modeled as the outcome of
#' *searching* for aquatic habitats.
#'
#' Each habitat is assigned a *search weight* \eqn{(w).}
#'
#' Habitat availability in a patch is the sum of
#' the search weights of all the habitats in that patch.
#'
#' Habitat availability \eqn{(Q)} is computed
#' using the habitat matrix \eqn{(\mathbf{N})}:
#'
#' \deqn{Q = \mathbf{N}\cdot w}
#'
#' + Patch emigration rates
#' and egg laying rates by adult mosquitoes
#' can be modeled as a functional response to
#' habitat availability.
#'
#' @note
#' + \eqn{\left|w\right| =}`nHabitats`
#' + \eqn{\left|Q\right| =}`nPatches`
#'
#' @seealso [habitat_matrix], [laying_matrix]
#'
#' @name habitat_availability
#'
#' @aliases xds_info_available_habitats
NULL


