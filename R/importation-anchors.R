# Malaria Importation ----

#' @title Malaria Importation 
#' 
#' @description
#' 
#' Malaria can be imported from outside an area when residents acquire infections
#' while traveling or when infected visitors spend time in the area, get bitten by
#' mosquitoes, and infect them.
#'
#' For the travel pathway, see [travel_malaria]. Importation through infectious
#' visitors depends on [visitor_availability] and [visitor_infectiousness].
#'
#' The importation junction represents these processes using four terms:
#'
#' \describe{
#'   \item{[time_away]}{the fraction of time residents spend outside the area}
#'   \item{[travel_eir]}{the EIR residents experience while traveling}
#'   \item{[visitor_availability]}{the availability of non-resident humans to mosquitoes}
#'   \item{[visitor_infectiousness]}{the probability a mosquito becomes infected after feeding on a visitor}
#' }
#'
#' These parameters and variables are fully integrated into the interfaces that compute
#' blood feeding, transmission, and exposure. By default, they are set to have no effect,
#' but they can be
#' configured using setup functions.
#'
#' @note
#' [Importation] is called by [xds_compute_terms].
#'
#' There are no terms to model importation by immigrating infected mosquitoes.
#'
#' @seealso
#' + **Terms** --- [time_away], [travel_eir], [visitor_availability],
#'   [visitor_infectiousness]
#' + **Setup** --- [setup_visitors], [setup_vis_kappa], [setup_time_away],
#'   [setup_travel_eir]
#' + **Get and change** --- [get_visitors], [change_visitors],
#'   [get_vis_kappa], [change_vis_kappa], [get_time_away],
#'   [change_time_away], [get_travel_eir], [change_travel_eir]
#' + **Computation** --- [update_visitors], [update_vis_kappa], [update_time_away],
#'   [update_travel_eir], [importation_dynamics]
#'
#' @name malaria_importation
#' @aliases xds_info_importation xds_info_malaria_importation
NULL

