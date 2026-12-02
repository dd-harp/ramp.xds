# X 

#' @title Setup the Habitat Interface for Egg Laying and Emergence
#'
#' @description Set up a part of the `xds` object that defines the interface for egg laying
#' @details
#' This implements a model for egg laying described by Wu SL, *et al.*, (2023).
#'
#' Modular computation in **`ramp.xds`** requires a rigid interface
#' to guarantee mathematical consistency for egg laying and emergence.
#' This function initializes lists in `xds_obj$terms` for the first vector species:
#' - `G`: eggs laid by adults in each patch
#' - `eta`: the number of eggs laid in each habitat
#' - `alpha`: emergence from each habitat
#' - `Lambda`: emergence in each patch
#' - `Q` and `Qall`: habitat availability in each patch, initialized to one
#'
#' The egg-laying and emergence terms are initialized to zero.
#' In `xds_obj$patches`, it initializes `bad_habitats` and `ovitraps`
#' to zero in each patch, with static port objects.
#'
#' This function is called by [make_xds_object_template].
#' Habitat membership is configured separately by [setup_habitats].
#' @references{\insertRef{WuSL2023SpatialDynamics}{ramp.xds} }
#' @param xds_obj an **`xds`** model object
#'
#' @return an **`xds`** model object
#' @importFrom Rdpack reprompt
#' @seealso The habitat membership matrix is created by [make_habitat_matrix()]
#' @keywords internal
#' @export
setup_egg_laying_interface = function(xds_obj){

  # Eggs Laid x Patch
  xds_obj$terms$G <- list()
  xds_obj$terms$G[[1]] <- rep(0, xds_obj$nPatches)

  # Eggs Laid x Habitat
  xds_obj$terms$eta <- list()
  xds_obj$terms$eta[[1]] <- rep(0, xds_obj$nHabitats)

  # Emergence x Habitat
  xds_obj$terms$alpha <- list()
  xds_obj$terms$alpha[[1]] <- rep(0, xds_obj$nHabitats)

  # Emergence x Patch
  xds_obj$terms$Lambda <- list()
  xds_obj$terms$Lambda[[1]] <- rep(0, xds_obj$nPatches)

  # Habitat Availability
  xds_obj$terms$Q <- list()
  xds_obj$terms$Q[[1]] <- rep(1, xds_obj$nPatches)

  xds_obj$terms$Qall <- list()
  xds_obj$terms$Qall[[1]] <- rep(1, xds_obj$nPatches)

  # Bad Habitats
  xds_obj$patches$bad_habitats_obj = list()
  xds_obj$patches$bad_habitats_obj[[1]] = make_static_obj()

  xds_obj$patches$bad_habitats = list()
  xds_obj$patches$bad_habitats[[1]] = rep(0, xds_obj$nPatches)

  # Ovitraps

  xds_obj$patches$ovitraps_obj = list()
  xds_obj$patches$ovitraps_obj[[1]] = make_static_obj()

  xds_obj$patches$ovitraps = list()
  xds_obj$patches$ovitraps[[1]] = rep(0, xds_obj$nPatches)

  return(xds_obj)
}

#' @title Set up the aquatic habitats
#'
#' @description Set up a part of the `xds` object that defines the interface for egg laying.
#' 
#' @details
#' Store habitat membership and multiplicity, set up the habitat matrix,
#' and initialize the laying matrix list.
#' 
#' @inheritSection habitat_vector Habitat Vector
#' @inheritSection habitat_matrix Habitat Matrix
#'  
#' @param xds_obj an **`xds`** model object
#' @param habitat_membership a vector of positive integer patch indices
#' @param habitat_multiplicity the number of habitat replicates
#' 
#' @return an **`xds`** model object
#' 
#' @importFrom Rdpack reprompt
#' @seealso The habitat membership matrix is created by [make_habitat_matrix()]
#' @keywords internal
#' @export
setup_habitats = function(xds_obj, habitat_membership,
                          habitat_multiplicity){
  habitat_membership = as.integer(habitat_membership)
  stopifnot(habitat_membership>0)
  habitat_multiplicity = checkIt(habitat_multiplicity, 
                             length(habitat_membership))
  check_habitat_multiplicity(habitat_multiplicity, length(habitat_membership))
  habitat_multiplicity = checkIt(habitat_multiplicity, 
                                 length(habitat_membership), "integer")
  # Habitat and Laying Matrices
  habitats = make_static_obj()
  habitats$habitat_membership <- habitat_membership
  habitats$habitat_multiplicity <- habitat_multiplicity
  habitats$habitat_features <- list()
  xds_obj$habitats <- habitats
  xds_obj$habitats$matrix = make_habitat_matrix(
    xds_obj$nPatches, habitat_membership
  )
  xds_obj$habitats$laying_matrix = list()

  return(xds_obj)
}

#' @title Make the habitat matrix 
#' 
#' @description Make the habitat matrix \eqn{(\mathbf{N})} from the habitat vector.
#' 
#' @inheritSection habitat_vector Habitat Vector
#' 
#' @inheritSection habitat_matrix Habitat Matrix
#' 
#' @param nPatches the number of patches
#' @param habitat_membership a habitat vector (see [habitat_vector])
#' @return the habitat matrix
#' @seealso [get_habitat_matrix()]
#' @examples
#' make_habitat_matrix(3, c(1,1,2,2,2))
#' @export
#' @keywords internal
make_habitat_matrix = function(nPatches, habitat_membership){
  nHabitats = length(habitat_membership)
  habitat_matrix = matrix(0, nPatches, nHabitats)
  habitat_matrix[cbind(habitat_membership, 1:nHabitats)]=1
  return(habitat_matrix)
}

#' @title Get habitat membership
#'
#' @description Inspect the patch index for each modeled aquatic habitat.
#'
#' @param xds_obj an **`xds`** model object
#' @return a positive integer vector of length `nHabitats`
#' @export
get_habitat_membership <- function(xds_obj) {
  return(xds_obj$habitats$habitat_membership)
}



#' @title Get habitats 
#'
#' @description Get the stored information about habitats, including
#' + the habitat membership vector
#' + habitat multiplicity
#' + habitat features
#'
#' @param xds_obj an **`xds`** model object
#' @return a list with stored habitat information
#' @export
get_habitats <- function(xds_obj) {
  membership=xds_obj$habitats$habitat_membership
  multiplicity=xds_obj$habitats$habitat_multiplicity
  features = xds_obj$habitats$habitat_features
  return(list(membership=membership, multiplicity=multiplicity, features-features))
}

#' @title Get habitat matrix, \eqn{N}
#' @description Inspect the habitat membership matrix.
#' @param xds_obj an **`xds`** model object
#' @param multiplicity report with habitat multiplicity
#' @return a [matrix]
#' @seealso [make_habitat_matrix()], [habitat_matrix]
#' @export
get_habitat_matrix = function(xds_obj, multiplicity=FALSE){
  M <- xds_obj$habitats$matrix
  if(multiplicity){
    m <- get_habitat_multiplicity(xds_obj)
    M <- M %*% diag(m, length(m))
  } 
  return(M)
}


#' @title Aquatic Habitat Dynamics
#'
#' @description Update habitat search weights, unsuitable habitats,
#' and ovitraps, and update resource availability for egg laying.
#'
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#'
#' @return an **`xds`** model object
#' @seealso [setup_egg_laying_interface()]
#' @export
#' @keywords internal
AquaticHabitats = function(t, y, xds_obj){
  UseMethod("AquaticHabitats", xds_obj$habitats)
}

#' @title Aquatic Habitat Dynamics
#' @description Computes eggs laid, leaving the
#' habitat interface unmodified. 
#' @inheritParams AquaticHabitats
#' @return an **`xds`** model object
#' @export
#' @keywords internal
AquaticHabitats.static = function(t, y, xds_obj){
  xds_obj = compute_eggs_laid(t, y, xds_obj)
  return(xds_obj)
}

#' @title Aquatic Habitat Dynamics
#' @description Updates habitat availability with exogenous forcing
#' on a parameter affecting habitat availability.
#' @inheritParams AquaticHabitats
#' @return an **`xds`** model object
#' @export
#' @keywords internal
AquaticHabitats.dynamic = function(t, y, xds_obj){
  return(habitat_dynamics(t,y,xds_obj))
}

#' @title Habitat Dynamics 
#' 
#' @description Update habitat search weights, unsuitable habitats,
#' and ovitraps, and update resource availability for egg laying.
#' 
#' @inheritParams EggLaying
#' @return an **`xds`** model object
#' @export
#' @keywords internal
habitat_dynamics = function(t, y, xds_obj){
  for(s in 1:xds_obj$nVectorSpecies){
    xds_obj = update_habitat_search_weights(t, y, xds_obj, s) 
    xds_obj = update_bad_habitats(t, y, xds_obj, s)
    xds_obj = update_ovitraps(t, y, xds_obj, s)
  }
  xds_obj = update_all_available_water(xds_obj)
  return(xds_obj)
}


#' @title Update availability of egg-laying habitats
#' @description Set the values of \eqn{Q} and \eqn{Q_{all}}, which describe the availability of any habitat
#' or device that would attract mosquitoes and induce them to lay eggs.
#' @param xds_obj an **`xds`** model object
#' @return an **`xds`** model object
#' @seealso [F_available_habitat]
#' @export
#' @keywords internal
update_all_available_water = function(xds_obj){with(xds_obj,{
  for(s in 1:xds_obj$nVectorSpecies){
    Q = F_available_habitat(
      habitats$matrix, L_obj[[s]]$search_weights,
      habitats$habitat_multiplicity
    )
    xds_obj$terms$Q[[s]] = Q
    Qall = F_all_available_water(Q, patches$bad_habitats[[s]], patches$ovitraps[[s]])
    xds_obj$terms$Qall[[s]] = Qall
  }
  return(xds_obj)
})}



#' @title Compute habitat availability
#'
#' @description This function computes habitat availability.
#'
#' @details The availability of the habitats that we have defined in the model, denoted \eqn{Q}, sums search weights, \eqn{w}, by patch
#' using the habitat membership matrix, \eqn{N}, and we can compute
#' \deqn{Q = {N} \cdot (m \odot w),}
#' where `m` is habitat multiplicity and `w` is the per-habitat search weight.
#' @param habitat_matrix the membership matrix, \eqn{N}
#' @param search_weights the per-habitat search weights, \eqn{w}
#' @param habitat_multiplicity the number of habitat replicates
#' @return a [vector] describing habitat availability, \eqn{Q}, of length `nPatches`
#' @seealso This function is called by [update_all_available_water]
#' @seealso [make_habitat_matrix] discusses \eqn{N}
#' @seealso The availability of ovitraps and bad habitats is set up in [setup_egg_laying_interface]
#' @export
#' @keywords internal
F_available_habitat = function(habitat_matrix, search_weights,
                               habitat_multiplicity=1){
  Q <- habitat_matrix %*% (search_weights * habitat_multiplicity)
  return(as.vector(Q))
}

#' @title Compute Available Laying Sites, \eqn{Q_{all}}
#'
#' @description Mosquitoes lay eggs in aquatic habitats, in
#' water bodies that are unsuitable for larval development
#' (bad habitats), and in ovitraps.
#'
#' @details Habitat availability denoted \eqn{Q},
#' sums multiplicity-weighted, per-copy habitat search weights, \eqn{w}, by patch
#' using the habitat membership matrix, \eqn{N}, with multiplicity \eqn{m}:
#' \deqn{Q = {N} \cdot (m \odot w).}
#'
#' If some ovitraps (\eqn{Q_t}) and bad_habitats (\eqn{Q_b}) are
#' also available, then total availability of laying sites is
#' \deqn{Q_{all} = Q + Q_t + Q_b.}
#'
#' @note Habitat availability is computed elsewhere and stored in `xds_obj$terms$Q`, ovitrap availability in `xds_obj$patches$ovitraps`, and bad-habitat availability in `xds_obj$patches$bad_habitats`.
#'
#' @param Q the availability of habitats
#' @param Q_traps the availability of traps
#' @param Q_bad the availability of unsuitable habitats
#'
#' @return Availability of laying sites, \eqn{Q_{all}}
#'
#' @seealso This function is called by [update_all_available_water]
#' @seealso [make_habitat_matrix] discusses \eqn{N}
#'
#' @seealso The availability of traps and bad habitats is set up in [setup_egg_laying_interface]
#' @export
#' @keywords internal
F_all_available_water = function(Q, Q_traps, Q_bad){
  Qall <- Q + Q_traps + Q_bad
  return(as.vector(Qall))
} 
