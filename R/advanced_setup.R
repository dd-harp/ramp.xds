# Y 

# Advanced setup for ramp.xds ----

#' @title Advanced setup for **`ramp.xds`**
#'
#' @description
#' 
#' Advanced setup implements *progressive elaboration* after basic setup (see [xds_basic_setup])
#'
#' @section Setup log:
#' Advanced port setup records its function name, system time, evaluated
#' arguments, and options in `xds_obj$log`. Internal setup and parameter changes
#' are nested under the operation that called them. List-method redispatch is
#' recorded only once, and aliases use the canonical function name.
#' The model object itself is not copied into its log.
#' Use [xds_setup_from_log] to replay the recorded operations.
#' 
#' 
#' @section Humans / Hosts (**XH**):
#' 
#' + **Human Mobility**
#'    + Residency --- [residence_vector]
#'    + [Time Spent Matrix][time_spent_matrix] --- [setup_timespent]
#'    + [Time Away][time_away] --- [setup_time_away]
#' 
#' + **Human Demography** 
#'    + Births --- [setup_births] 
#'    + Deaths --- [setup_deaths]
#'    + Migration 
#'    + Stratify by Age
#' 
#' + **Care Seeking and Treatment**
#'    + Heterogeneous Care Seeking
#'    + Mass Drug Administration --- setup_mda
#'    + Mass Screen and Treat  --- setup_msat
#'    
#' + **Travel Malaria**
#'    + [Time Away][time_away] --- [setup_time_away]
#'    + [Travel EIR][travel_eir] --- [setup_travel_eir] 
#'    + Heterogeneous Travel
#' 
#' + **Heterogeneity** --- Progressive Stratification
#'    + Stratify by Age
#'    + Heterogeneous Biting
#'    + Heterogeneous Travel
#'    + Heterogeneous Care Seeking
#'    
#' 
#' @section Adult Mosquitoes (**MY**): 
#' 
#' + **Blood Feeding** 
#' 
#'    + \eqn{f} --- [setup_f] or [setup_blood_feeding_rates]
#' 
#'    + \eqn{q} --- [setup_q] or [setup_human_fraction]
#' 
#' + **Survival and Dispersal** 
#' 
#'    + \eqn{g} --- [setup_g] or [setup_mosquito_mortality]
#' 
#'    + \eqn{\sigma} --- [setup_sigma] or [setup_mosy_emigration]
#' 
#'    + \eqn{\mu} --- [setup_mu] or [setup_emigration_loss]
#'    
#'    + \eqn{K} --- [setup_K_matrix]
#' 
#' + **Egg Laying** 
#' 
#'    + \eqn{\nu} --- [setup_nu] | [setup_egg_batch_rates]
#'    
#'    + \eqn{\Gamma} --- eggs per batch (use [change_MY_pars])
#' 
#' + **Extrinsic Incubation Period** or \eqn{\tau} --- [setup_eip]
#' 
#' + **Daily Activity Pattern** or \eqn{F_c(t)} ---  [setup_F_circadian]
#' 
#' + **Resources**
#' 
#'    + **Vertebrate Hosts / Blood** 
#' 
#'        + Search Weights: [setup_blood_search_weights]
#' 
#'        + Other Blood Hosts: [setup_other_blood_hosts]
#' 
#'        + Blood Traps: [setup_blood_traps] 
#' 
#'    + **Aquatic Habitats** 
#'    
#'        + Habitat Vector --- [habitat_vector]
#'    
#'        + Search Weights: [setup_habitat_search_weights] 
#'    
#'        + Unsuitable Habitats: [setup_bad_habitats]
#'    
#'        + Ovitraps: [setup_ovitraps]
#'    
#'    + **Sugar Sources** --- [setup_sugar][ramp.forcing::setup_sugar]
#' 
#' @section Trivial Modules: 
#' 
#' + [change_mean_forcing]
#' 
#' + **Seasonality** [change_season]
#' 
#' + **Trend** [change_season]
#' 
#' + **Shock** [change_season]
#' 
#' @section Spatial Dynamics: 
#' 
#' + **Human Mobility**
#'    + Residency --- [residence_vector]
#'    + [Time Spent Matrix][time_spent_matrix] --- [setup_timespent]
#'    + [Time Away][time_away] --- [setup_time_away]
#' 
#' + **Mosquito Dispersal**
#'    + [Mosquito Dispersal Matrix][xds_info_mosquito_dispersal] --- [setup_K_matrix] 
#'    + Mosquito Emigration: 
#'        - Patch Emigration Rates --- [setup_mosy_emigration]
#'        - Emigration Loss --- [setup_emigration_loss]
#' 
#' @section Heterogeneous Exposure:
#' 
#' + **Environmental Heterogeneity** --- [setup_exposure]
#' 
#' + **Heterogeneous Biting** 
#' 
#' + [**Travel Malaria**][travel_malaria]
#'    + [Time Away][time_away] --- [setup_time_away]
#'    + [Travel EIR][travel_eir] --- [setup_travel_eir]
#'    + Heterogeneous Travel
#' 
#' @section Malaria Importation:
#' 
#' + [**Travel Malaria**][travel_malaria]
#'    + [Time Away][time_away] --- [setup_time_away] 
#'    + [Travel EIR][travel_eir] --- [setup_travel_eir]
#' 
#' + **Visitors** 
#'    +  [Visitor Availability][visitor_availability] --- [setup_visitors] 
#'    + [Visitor Infectiousness][visitor_infectiousness] --- [setup_vis_kappa]
#' 
#' 
#' @section Weather:
#' 
#' + Temperature [ramp.forcing::setup_temperature] 
#' + Rainfall 
#' + Humidity
#' 
#' 
#' @section Vector Control:
#' 
#' + Indoor Residual Spraying
#' 
#' + Bed Nets
#' 
#' + Larval Source Management 
#' 
#' + Attractive Toxic Sugar Baits
#'
#' 
#' @section Habitat Dynamics: 
#' 
#' + [xds_info_aquatic_habitats]
#' 
#' + [xds_port_ovitraps]
#' 
#' 
#' 
#' @name xds_advanced_setup
#' @aliases xds_info_advanced_setup
NULL