# X 

# Searching for Aquatic Habitats ----

#' @title Searching for Aquatic Habitats
#'
#' @description
#' 
#' Mosquitoes have adult and aquatic phases
#'  
#' Each modeled aquatic habitat is assigned a *search weight* \eqn{(w_i)}, 
#' a measure of how easily it is found by an adult mosquito
#' searching for habitats to lay eggs. [Habitat availability][habitat_availability] 
#' in the \eqn{j^{th}} patch is the sum of the search weights in that patch: 
#' \deqn{Q_j = \sum_{i \in j} w_i}
#' 
#' 
#' The search weights are used to allocate eggs laid by
#' mosquitoes among patches: if \eqn{w_i} is the 
#' search weight for the \eqn{i^{th}} habitat in the \eqn{j^{th}}
#' patch, and \eqn{Q_j}
#' is the sum of all the search weights for the aquatic
#' habitats in the \eqn{j^{th}} patch, then of the eggs
#' laid in modeled aquatic habitats, it gets a fraction 
#' \deqn{\frac{\textstyle w_i}{\textstyle Q_j}}
#' 
#' In some models, the absolute value of the search weight is arbitrary,
#' so only relative values matter.  In other models, oviposition and
#' emigration rates can be computed as a functional response to habitat
#' availability, so the absolute value is also meaningful.
#' 
#' @section Multiplicity: 
#' 
#' If there are several aquatic habitats
#' in a patch that are essentially identical, 
#' the user can set [`habitat_multiplicity`] \eqn{m>1}, 
#' and each equation represents the dynamics for a class
#' of habitats. 
#' 
#' If \eqn{m_i>1} then the total search weight for that class is
#' \eqn{m_i w_i}, and
#' a searching mosquito will find a habitat
#' of that class with propensity
#' \deqn{\frac{\textstyle {m_i w_i}}{\textstyle Q_j}.}
# 
#' @name searching_for_habitats
NULL

# Aquatic Habitats ----

#' @title Aquatic Habitats
#'
#' @description
#'
#' Aquatic habitats are distributed among patches on a landscape.
#'\describe{
#'   \item{`habitat_membership`}{the [habitat vector][habitat_vector]}
#'   \item{`habitat_multiplicity`}{the number of identical physical habitats represented by each modeled habitat}
#'   \item{`nHabitats`}{the number of modeled habitats (`length(habitat_membership)`) }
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
#' Each modeled aquatic habitat is located in a patch and can represent
#' multiple identical physical habitats through `habitat_multiplicity`.
#'
#' The habitat vector is passed to a basic setup function
#' through the argument `habitat_membership`.
#'
#' + `habitat_membership` is a vector of positive integers
#' + `nHabitats <- length(habitat_membership)`
#'
#' @note Information
#' about patch locations is stored in the
#' *habitat vector.*
#'
#' @section Habitat Vector:
#'
#' A `habitat_membership` vector \eqn{(V)} indexes
#' the patches where each modeled aquatic habitat can be found.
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


# Habitat Availability ----

#' @title Available habitats
#'
#' @description
#'
#' \describe{
#'   \item{\eqn{Q}}{habitat availability}
#'   \item{\eqn{w}}{habitat search weights}
#'   \item{\eqn{m}}{habitat multiplicity}
#' }
#'
#' @section Habitat Availability:
#'
#' Egg laying by adult mosquitoes was modeled as the outcome of
#' *searching* for aquatic habitats.
#'
#' Each modeled habitat is assigned a per-copy *search weight* \eqn{(w)}
#' and a multiplicity \eqn{(m).}
#'
#' Habitat availability in a patch is the sum of
#' the multiplicity-weighted search weights of all modeled habitats in that patch.
#'
#' Habitat availability \eqn{(Q)} is computed
#' using the habitat matrix \eqn{(\mathbf{N})}:
#'
#' \deqn{Q = \mathbf{N}\cdot (m \odot w)}
#'
#' + Patch emigration rates
#' and egg laying rates by adult mosquitoes
#' can be modeled as a functional response to
#' habitat availability.
#'
#' @note
#' + \eqn{\left|w\right| = \left|m\right| =}`nHabitats`
#' + \eqn{\left|Q\right| =}`nPatches`
#'
#' @seealso [habitat_matrix], [laying_matrix]
#'
#' @name habitat_availability
#'
#' @aliases xds_info_available_habitats
NULL

