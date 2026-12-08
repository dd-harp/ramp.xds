# X 

# Emergence in ramp.xds ----

#' @title Adult Mosquito Emergence
#'
#' @description
#' Adult mosquitoes emerging from the aquatic habitats are added
#' to the adult mosquito population in their patch. It i 
#' 
#' 
#' @section Emergence: 
#' 
#' 
#' Adult mosquitoes break out of their pupal case and emerge from aquatic habitats: 
#' + for discrete-time systems, \eqn{\alpha} is the number that emerged on a day, per habitat 
#' + for differential equations, \eqn{\alpha} is the rate, per habitat, per day
#' + \eqn{\alpha} is computed by an **L**-component function \eqn{F_\alpha} or [`F_emerge`]
#' 
#' The variables in **L** component represent either a single habitat, or if 
#' \eqn{m>1}, a set of \eqn{m} identical habitats (see [habitat_multiplicity])
#' 
#' The dynamical term describing adult mosquitoes, per patch, is computed and stored. It is
#' + a number (`Lambda` or \eqn{\Lambda}) for discrete time systems
#' + rate (`Lambda` or \eqn{\Lambda}) for sytems of differential equations
#' 
#' It computed by getting \eqn{\alpha}: 
#' \deqn{\alpha=F_\alpha(t, y, ...)} 
#' The total emerging from each class of habitats is \deqn{m \odot \alpha}
#' The number of emerging adults, per patch, is
#' summed by taking a dot product with 
#' the habitat matrix \eqn{(\mathbf N)}:
#' \deqn{\Lambda = \mathbf{N} \cdot (m \odot \alpha)}
#' 
#' @seealso [habitat_matrix], [F_emerge], [habitat_multiplicity]
#'
#' @name emerging_adults
#' @aliases xds_info_emergence
NULL

#' @title Compute emerging adults
#'
#' @description 
#' 
#' \describe{
#' \item{\eqn{\Lambda} or `Lambda`}{the number of adults emerging in each patch, per day}
#' }
#' 
#' Compute the number of emergent adults, per patch. 
#' 
#' 
#' @inheritSection emerging_adults Emergence
#' 
#' @note The number of emerging adults is stored as `xds_obj$terms$Lambda[[s]]`
#' 
#' @seealso [xds_info_interfaces]
#' 
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @return an **`xds`** model object
#' @export
#' @keywords internal
Emergence = function(t, y, xds_obj){
  for(s in 1:xds_obj$nVectorSpecies){
    N = xds_obj$habitats$matrix
    alpha = F_emerge(t, y, xds_obj, s)
    xds_obj$terms$alpha[[s]] = alpha
    habitat_multiplicity <- get_habitat_multiplicity(xds_obj)
    xds_obj$terms$Lambda[[s]] = N %*% (habitat_multiplicity * alpha)
  } 
  return(xds_obj)
}
 