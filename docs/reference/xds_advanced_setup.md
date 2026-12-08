# Advanced setup for **`ramp.xds`**

Advanced setup implements *progressive elaboration* after basic setup
(see
[xds_basic_setup](https://dd-harp.github.io/ramp.xds/reference/xds_basic_setup.md))

## Setup log

Advanced port setup records its function name, system time, evaluated
arguments, and options in `xds_obj$log`. Internal setup and parameter
changes are nested under the operation that called them. List-method
redispatch is recorded only once, and aliases use the canonical function
name. The model object itself is not copied into its log. Use
[xds_setup_from_log](https://dd-harp.github.io/ramp.xds/reference/xds_setup_from_log.md)
to replay the recorded operations.

## Humans / Hosts (**XH**)

- **Human Mobility**

  - Residency —
    [residence_vector](https://dd-harp.github.io/ramp.xds/reference/residence_vector.md)

  - [Time Spent
    Matrix](https://dd-harp.github.io/ramp.xds/reference/time_spent_matrix.md)
    —
    [setup_timespent](https://dd-harp.github.io/ramp.xds/reference/setup_timespent.md)

  - [Time
    Away](https://dd-harp.github.io/ramp.xds/reference/time_away.md) —
    [setup_time_away](https://dd-harp.github.io/ramp.xds/reference/setup_time_away.md)

- **Human Demography**

  - Births —
    [setup_births](https://dd-harp.github.io/ramp.xds/reference/setup_births.md)

  - Deaths —
    [setup_deaths](https://dd-harp.github.io/ramp.xds/reference/setup_deaths.md)

  - Migration

  - Stratify by Age

- **Care Seeking and Treatment**

  - Heterogeneous Care Seeking

  - Mass Drug Administration — setup_mda

  - Mass Screen and Treat — setup_msat

- **Travel Malaria**

  - [Time
    Away](https://dd-harp.github.io/ramp.xds/reference/time_away.md) —
    [setup_time_away](https://dd-harp.github.io/ramp.xds/reference/setup_time_away.md)

  - [Travel
    EIR](https://dd-harp.github.io/ramp.xds/reference/travel_eir.md) —
    [setup_travel_eir](https://dd-harp.github.io/ramp.xds/reference/setup_travel_eir.md)

  - Heterogeneous Travel

- **Heterogeneity** — Progressive Stratification

  - Stratify by Age

  - Heterogeneous Biting

  - Heterogeneous Travel

  - Heterogeneous Care Seeking

## Adult Mosquitoes (**MY**)

- **Blood Feeding**

  - \\(f\\) —
    [setup_f](https://dd-harp.github.io/ramp.xds/reference/setup_f.md)
    or
    [setup_blood_feeding_rates](https://dd-harp.github.io/ramp.xds/reference/setup_f.md)

  - \\(q\\) —
    [setup_q](https://dd-harp.github.io/ramp.xds/reference/setup_q.md)
    or
    [setup_human_fraction](https://dd-harp.github.io/ramp.xds/reference/setup_q.md)

- **Survival and Dispersal**

  - \\(g\\) —
    [setup_g](https://dd-harp.github.io/ramp.xds/reference/setup_g.md)
    or
    [setup_mosquito_mortality](https://dd-harp.github.io/ramp.xds/reference/setup_g.md)

  - \\(\sigma\\) —
    [setup_sigma](https://dd-harp.github.io/ramp.xds/reference/setup_sigma.md)
    or
    [setup_mosy_emigration](https://dd-harp.github.io/ramp.xds/reference/setup_sigma.md)

  - \\(\mu\\) —
    [setup_mu](https://dd-harp.github.io/ramp.xds/reference/setup_mu.md)
    or
    [setup_emigration_loss](https://dd-harp.github.io/ramp.xds/reference/setup_mu.md)

  - \\(K\\) —
    [setup_K_matrix](https://dd-harp.github.io/ramp.xds/reference/setup_K_matrix.md)

- **Egg Laying**

  - \\(\nu\\) —
    [setup_nu](https://dd-harp.github.io/ramp.xds/reference/setup_nu.md)
    \|
    [setup_egg_batch_rates](https://dd-harp.github.io/ramp.xds/reference/setup_nu.md)

  - \\(\Gamma\\) — eggs per batch (use
    [change_MY_pars](https://dd-harp.github.io/ramp.xds/reference/change_MY_pars.md))

- **Extrinsic Incubation Period** or \\(\tau\\) —
  [setup_eip](https://dd-harp.github.io/ramp.xds/reference/setup_eip.md)

- **Daily Activity Pattern** or \\(F_c(t)\\) —
  [setup_F_circadian](https://dd-harp.github.io/ramp.xds/reference/setup_F_circadian.md)

- **Resources**

  - **Vertebrate Hosts / Blood**

    - Search Weights:
      [setup_blood_search_weights](https://dd-harp.github.io/ramp.xds/reference/setup_blood_search_weights.md)

    - Other Blood Hosts:
      [setup_other_blood_hosts](https://dd-harp.github.io/ramp.xds/reference/setup_other_blood_hosts.md)

    - Blood Traps:
      [setup_blood_traps](https://dd-harp.github.io/ramp.xds/reference/setup_blood_traps.md)

  - **Aquatic Habitats**

    - Habitat Vector —
      [habitat_vector](https://dd-harp.github.io/ramp.xds/reference/habitat_vector.md)

    - Search Weights:
      [setup_habitat_search_weights](https://dd-harp.github.io/ramp.xds/reference/setup_habitat_search_weights.md)

    - Unsuitable Habitats:
      [setup_bad_habitats](https://dd-harp.github.io/ramp.xds/reference/setup_bad_habitats.md)

    - Ovitraps:
      [setup_ovitraps](https://dd-harp.github.io/ramp.xds/reference/setup_ovitraps.md)

  - **Sugar Sources** —
    [setup_sugar](https://dd-harp.github.io/ramp.forcing/reference/setup_sugar.html)

## Trivial Modules

- [change_mean_forcing](https://dd-harp.github.io/ramp.xds/reference/change_mean_forcing.md)

- **Seasonality**
  [change_season](https://dd-harp.github.io/ramp.xds/reference/change_season.md)

- **Trend**
  [change_season](https://dd-harp.github.io/ramp.xds/reference/change_season.md)

- **Shock**
  [change_season](https://dd-harp.github.io/ramp.xds/reference/change_season.md)

## Spatial Dynamics

- **Human Mobility**

  - Residency —
    [residence_vector](https://dd-harp.github.io/ramp.xds/reference/residence_vector.md)

  - [Time Spent
    Matrix](https://dd-harp.github.io/ramp.xds/reference/time_spent_matrix.md)
    —
    [setup_timespent](https://dd-harp.github.io/ramp.xds/reference/setup_timespent.md)

  - [Time
    Away](https://dd-harp.github.io/ramp.xds/reference/time_away.md) —
    [setup_time_away](https://dd-harp.github.io/ramp.xds/reference/setup_time_away.md)

- **Mosquito Dispersal**

  - [Mosquito Dispersal
    Matrix](https://dd-harp.github.io/ramp.xds/reference/xds_info_mosquito_dispersal.md)
    —
    [setup_K_matrix](https://dd-harp.github.io/ramp.xds/reference/setup_K_matrix.md)

  - Mosquito Emigration:

    - Patch Emigration Rates —
      [setup_mosy_emigration](https://dd-harp.github.io/ramp.xds/reference/setup_sigma.md)

    - Emigration Loss —
      [setup_emigration_loss](https://dd-harp.github.io/ramp.xds/reference/setup_mu.md)

## Heterogeneous Exposure

- **Environmental Heterogeneity** —
  [setup_exposure](https://dd-harp.github.io/ramp.xds/reference/setup_exposure.md)

- **Heterogeneous Biting**

- [**Travel
  Malaria**](https://dd-harp.github.io/ramp.xds/reference/travel_malaria.md)

  - [Time
    Away](https://dd-harp.github.io/ramp.xds/reference/time_away.md) —
    [setup_time_away](https://dd-harp.github.io/ramp.xds/reference/setup_time_away.md)

  - [Travel
    EIR](https://dd-harp.github.io/ramp.xds/reference/travel_eir.md) —
    [setup_travel_eir](https://dd-harp.github.io/ramp.xds/reference/setup_travel_eir.md)

  - Heterogeneous Travel

## Malaria Importation

- [**Travel
  Malaria**](https://dd-harp.github.io/ramp.xds/reference/travel_malaria.md)

  - [Time
    Away](https://dd-harp.github.io/ramp.xds/reference/time_away.md) —
    [setup_time_away](https://dd-harp.github.io/ramp.xds/reference/setup_time_away.md)

  - [Travel
    EIR](https://dd-harp.github.io/ramp.xds/reference/travel_eir.md) —
    [setup_travel_eir](https://dd-harp.github.io/ramp.xds/reference/setup_travel_eir.md)

- **Visitors**

  - [Visitor
    Availability](https://dd-harp.github.io/ramp.xds/reference/visitor_availability.md)
    —
    [setup_visitors](https://dd-harp.github.io/ramp.xds/reference/setup_visitors.md)

  - [Visitor
    Infectiousness](https://dd-harp.github.io/ramp.xds/reference/visitor_infectiousness.md)
    —
    [setup_vis_kappa](https://dd-harp.github.io/ramp.xds/reference/setup_vis_kappa.md)

## Weather

- Temperature
  [ramp.forcing::setup_temperature](https://dd-harp.github.io/ramp.forcing/reference/setup_temperature.html)

- Rainfall

- Humidity

## Vector Control

- Indoor Residual Spraying

- Bed Nets

- Larval Source Management

- Attractive Toxic Sugar Baits

## Habitat Dynamics

- [xds_info_aquatic_habitats](https://dd-harp.github.io/ramp.xds/reference/xds_info_aquatic_habitats.md)

- [xds_port_ovitraps](https://dd-harp.github.io/ramp.xds/reference/ovitraps.md)
