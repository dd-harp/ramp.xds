


# The mixing matrix ----

#' @title The mixing matrix
#'
#' @description
#' \describe{
#'   \item{\eqn{\beta}}{the biting distribution matrix}
#' }
#'
#' @section Mixing Matrix:
#' 
#' The mixing matrix maps mosquito biting density in patches to per-capita
#' biting rates in human/host population strata.
#' It uses the same search weights and time at risk as [available_blood_hosts].
#'
#' For a host species, the mixing matrix is an `nStrata` \eqn{\times}
#' `nPatches` matrix:
#' \deqn{\beta =
#' \mbox{diag}(w) \cdot \Psi^T \cdot \mbox{diag}\left(\frac {1}{\textstyle{W_H}}\right)}
#' 
#' Here, \eqn{W_H} is total local host availability, summed over host species.
#' [F_beta] replaces zero entries of \eqn{W_H} with one before dividing,
#' to avoid division by zero.
#'
#' For one host species, the fraction of bites on local hosts in patch
#' \eqn{j} received by stratum \eqn{i} is \eqn{H_i \beta_{i,j}}.
#' The entries of \eqn{\beta} alone are per-capita allocation weights,
#' not fractions of bites.
#'
#' If \eqn{D} is mosquito biting density in each patch and \eqn{\ell}
#' is the local fraction, then the biting rate in each stratum is:
#' \deqn{\beta \cdot (\ell D)}
#' The product \eqn{\ell D} is element-wise.
#' Using infective biting density gives the daily local EIR.
#'
#' @seealso [available_blood_hosts], [F_beta], [F_hbr], [F_eir],
#' [xds_info_local_fraction], [xds_info_transmission]
#' 
#' @name mixing_matrix
NULL


# Transmission ----

#' @title Transmission
#' 
#' @description
#' In transmission, a quantity called the *local fraction* gets computed, and then
#' the model computes terms describing parasite transmission: 
#' + `beta` -- the bite distribution matrix  
#' + `eir` -- the daily EIR  
#' + `kappa` -- the net infectiousness 
#' 
#' @seealso [xds_info_local_fraction]
#' @name xds_info_transmission 
NULL

# The Local Fraction ----

#' @title The Local Fraction
#' 
#' @description
#' The blood feeding and transmission interface is set up to ensure 
#' mathematical consistency: all mosquito blood feeding should
#' be accounted for. In models with visitors, the visitor population
#' contributes to local host availability and absorbs a fraction of 
#' blood feeding. The fraction on local hosts is computed as `local_frac` 
#' 
#'  
#' @name xds_info_local_fraction 
NULL
