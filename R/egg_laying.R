# X 

# The laying matrix ----

#' @title The laying matrix
#'
#' @description
#' \describe{
#'   \item{\eqn{\mathbf{U}}}{The laying matrix}
#' }
#'
#' @section Laying Matrix:
#'
#' The egg laying matrix \eqn{(\mathbf {U})} distributes
#' the eggs laid by the adult mosquitoes in each patch
#' among the aquatic habitats in that
#' patch by relative availability.
#'
#' The algorithm is motivated by *searching* for aquatic habitat.
#' Each modeled habitat is assigned a per-copy *search weight* \eqn{(w)}
#' and a multiplicity \eqn{(m)}, the number of habitat replicates.
#' 
#' Habitat availability \eqn{(Q)} sums
#' multiplicity-weighted search weights by patch. 
#' Of the eggs laid in productive habitats in the \eqn{j^{th}} patch,
#' the fraction laid in each physical copy of the \eqn{i^{th}} modeled
#' habitat is \eqn{w_i / Q_j.}
#'
#' This is computed by constructing the laying matrix, \eqn{\mathbf U},
#' an `nHabitats` \eqn{\times} `nPatches` matrix. To
#' avoid division-by-zero errors
#' for patches with no available habitats, a quantity
#' \eqn{\epsilon = 1e-14} is added
#' to availability:
#' \deqn{
#' \mathbf{U}=
#' \mbox{diag}\left( w \right)
#' \cdot \mathbf{N}^T \cdot
#' \mbox{diag} \left( \frac{1}{\textstyle{Q + \epsilon}} \right)
#' }
#'
#' @seealso [habitat_availability]
#'
#' @name laying_matrix
#' @aliases xds_info_laying_matrix
NULL

# Egg Laying in ramp.xds ----

#' @title Egg Laying in **`ramp.xds`**
#'
#' @description
#'
#' \describe{
#'   \item{\eqn{\eta}}{The number of eggs laid in each habitat each day}
#'   \item{\eqn{G}}{Number of eggs laid by adult mosquitoes in each patch, each day}
#'   \item{\eqn{\zeta}}{Fraction of eggs laid in a suitable habitat}
#'   \item{\eqn{\mathbf{U}}}{The laying matrix}
#' }
#'
#' @section Egg Laying:
#'
#' **Egg Laying in Patches** --- The number of eggs laid by adult mosquitoes in each patch \eqn{(G)}
#' is computed by an **MY** component function [F_eggs], typically:
#' \deqn{G = F_G(M).}
#'
#' **Habitats and Traps** --- Aquatic habitats compete with "bad habitats" (*i.e.*, water bodies where eggs
#' are laid that are not productive) and ovitraps for eggs laid. The availability
#' of each one in the patch is given by:
#' + \eqn{Q} --- habitat availability (see [habitat_availability])
#' + \eqn{W} --- availability of unsuitable habitats
#' + \eqn{O} --- availability of ovitraps
#'
#' \deqn{\zeta = \frac{\textstyle{Q}}{\textstyle{Q+W+O}}}
#'
#' **Laying in Habitats** --- eggs laid in habitats are distributed by the
#' laying matrix \eqn{(\mathbf{U})}. Each modeled habitat receives the eggs
#' for one physical copy; its total contribution across all copies is its
#' multiplicity times that per-copy amount.
#'
#' \deqn{\eta = \mathbf{U} \cdot \zeta G }
#'
#' @seealso [F_eggs], [habitat_availability], [laying_matrix]
#' @name egg_laying
#' @aliases xds_info_egg_laying
NULL

#' @title Compute eggs laid in aquatic habitats
#'
#' @description Compute the number of eggs laid at time \eqn{t} in each
#' modeled habitat, per physical copy.
#' 
#' @inheritSection habitat_matrix Habitat Matrix 
#'
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#'
#' @return an **`xds`** model object
#' @seealso [setup_egg_laying_interface()]
#' @export
#' @keywords internal
EggLaying = function(t, y, xds_obj){
  UseMethod("EggLaying", xds_obj$habitats)
}

#' @title Compute eggs laid in aquatic habitats
#' @description 
#' Compute egg laying when the laying matrix doesn't change.
#' 
#' @inheritParams EggLaying
#' @return an **`xds`** model object
#' @export
#' @keywords internal
EggLaying.static = function(t, y, xds_obj){
  xds_obj = compute_eggs_laid(t, y, xds_obj)
  return(xds_obj)
}

#' @title Compute eggs laid
#' @description Computes eggs laid with exogenous forcing
#' on a parameter affecting habitat availability.
#' @inheritParams EggLaying
#' @return an **`xds`** model object
#' @export
#' @keywords internal
EggLaying.dynamic = function(t, y, xds_obj){
  return(egg_laying_dynamics(t, y, xds_obj))
}

#' @title Egg laying dynamics 
#' 
#' @description 
#' Update the laying matrix and compute eggs laid.
#' 
#' @seealso [laying_matrix], [egg_laying]
#' 
#' @inheritParams EggLaying
#' @return an **`xds`** model object
#' @export
#' @keywords internal
egg_laying_dynamics = function(t, y, xds_obj){
  xds_obj = update_U_matrix(xds_obj)
  xds_obj = compute_eggs_laid(t, y, xds_obj)
  return(xds_obj)
}

#' @title Compute egg laying
#' 
#' @description 
#' 
#' \describe{
#'   \item{\eqn{\eta} or `eta`}{eggs laid, per habitat}
#' }
#' 
#' Compute \eqn{\eta}: 
#' + for discrete time systems, the number of eggs laid in each aquatic habitat on a day
#' + for differential equations, the rate that eggs are laid in each aquatic habitat, per day
#' 
#' 
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @return an **`xds`** model object
#' @seealso [compute_eggs_laid]
#' @export
#' @keywords internal
compute_eggs_laid = function(t, y, xds_obj){
  with(xds_obj, {
    for(s in 1:nVectorSpecies){
      G = F_eggs(t, y, xds_obj, s)
      xds_obj$terms$G[[s]] = G
      Umatrix = habitats$laying_matrix[[s]]
      zeta <- terms$Q[[s]]/ (terms$Qall[[s]]+1e-12)
      eta = F_eta(G*zeta, Umatrix)
      xds_obj$terms$eta[[s]] = eta
    }
    return(xds_obj)
  })
}

#' @title Make the laying matrix
#'
#' @description
#' Make the egg laying matrix \eqn{(\mathbf {U})}; each row gives the egg
#' allocation for a habitat (or set of habitats, if habitat 
#' multiplicity is greater than 1)
#' 
#' @inheritSection habitat_matrix Habitat Matrix
#' @inheritSection habitat_availability Habitat Availability
#' @inheritSection laying_matrix Laying Matrix 
#' 
#' @param search_weights the habitat search weights
#' @param habitat_matrix the habitat membership matrix
#' @param Q the availability of egg-laying habitats
#' 
#' @return an `nHabitats` \eqn{\times} `nPatches` [matrix] describing egg distribution, \eqn{U}
#' @seealso The membership matrix \eqn{N} is computed by [make_habitat_matrix]
#' @seealso Total habitat availability, \eqn{Q}, is computed by [F_available_habitat]
#' @seealso The availability of ovitraps and bad habitats is set up in [setup_egg_laying_interface]
#' 
#' 
#' @export
#' @keywords internal
make_U_matrix= function(search_weights, habitat_matrix, Q){
  wts <- diag(as.vector(search_weights), length(search_weights))
  Qinv <- diag(1/as.vector(Q+1e-14), length(Q)) 
  lay_matrix = t(habitat_matrix %*% wts) %*% Qinv
  return(lay_matrix)
}

#' @title Update the laying matrices
#'
#' @description Update the stored egg laying matrices
#' for all the vector species. 
#' 
#' @seealso [habitat_matrix], [habitat_availability], [make_U_matrix]
#'
#' @param xds_obj an **`xds`** model object
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_U_matrix = function(xds_obj){with(xds_obj,{
  for(s in 1:nVectorSpecies){
    wts = get_habitat_search_weights(xds_obj, s)
    N = habitats$matrix
    Q = terms$Q[[s]]
    xds_obj$habitats$laying_matrix[[s]] = make_U_matrix(wts, N, Q)
  }
  return(xds_obj)
})}

#' @title Egg Laying in Habitats
#'
#' @description 
#' 
#' Computes egg distribution for the aquatic habitats.
#'
#' @param eggs_laid the number of eggs laid in habitats in each patch, a vector of length `nPatches`
#' @param U_matrix the egg laying matrix
#' 
#' @return a [vector], \eqn{\eta} where \eqn{\left|\eta\right|=}`nHabitats`
#'
#' @seealso [update_U_matrix]
#' @export
#' @keywords internal
F_eta = function(eggs_laid, U_matrix){
  eta = U_matrix %*% (eggs_laid)
  return(as.vector(eta))
}
