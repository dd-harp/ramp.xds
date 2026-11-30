# X

# Travel Malaria ----

#' @title Travel Malaria 
#'
#' @description
#'
#' Travel malaria is defined as exposure to malaria
#' acquired outside the area. The user can configure two ports:
#'
#' \describe{
#'   \item{[time_away] or \eqn{\delta}}{the fraction of time spent outside the area}
#'   \item{[travel_eir] or \eqn{E_\delta}}{the average daily EIR experienced during travel}
#' }
#' 
#' The rate of exposure to malaria for each population stratum while traveling is:
#' \deqn{\delta E_\delta}
#' 
#' The terms are integrated into the interfaces that
#' compute blood feeding, exposure, and transmission.
#' 
#' @seealso [travel_eir], [time_away], [malaria_importation],
#'   [xds_info_exposure]
#' 
#' @name travel_malaria
#' @aliases xds_info_travel_malaria
NULL


