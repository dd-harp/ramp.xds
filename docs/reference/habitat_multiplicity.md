# Habitat Multiplicity

- \\(m\\) or `m_hab`:

  habitat multiplicity — the number of aquatic habitats in each habitat
  class

In systems where a large number of aquatic habitats are essentially
identical, the number of dependent variables can be reduced by setting
\\(m\>1\\), in which case:

- each system of equations describing immature mosquito dynamics in
  aquatic habitats represents a *class* of habitats

- `nHabitats` \\((N_q)\\) is the number of habitat classes; the actual
  number of habitats is \\(\sum m\\). For more details, see
  [habitat_availability](https://dd-harp.github.io/ramp.xds/reference/habitat_availability.md)

## Note

Habitat multiplicity is a static feature of a model. It can be set in
two ways:

- During [basic
  setup](https://dd-harp.github.io/ramp.xds/reference/xds_basic_setup.md),
  it can be configured by passing `habitat_multiplicity`, a vector of
  positive integers with the same length as `habitat_membership`.

- it can be changed after basic setup using
  [change_habitat_multiplicity](https://dd-harp.github.io/ramp.xds/reference/change_habitat_multiplicity.md).

## See also

- [get_habitat_multiplicity](https://dd-harp.github.io/ramp.xds/reference/get_habitat_multiplicity.md),
  [check_habitat_multiplicity](https://dd-harp.github.io/ramp.xds/reference/check_habitat_multiplicity.md),
  [change_habitat_multiplicity](https://dd-harp.github.io/ramp.xds/reference/change_habitat_multiplicity.md)

- [habitat_search_weights](https://dd-harp.github.io/ramp.xds/reference/habitat_search_weights.md),
  [habitat_availability](https://dd-harp.github.io/ramp.xds/reference/habitat_availability.md)

- [emerging_adults](https://dd-harp.github.io/ramp.xds/reference/emerging_adults.md),
  [egg_laying](https://dd-harp.github.io/ramp.xds/reference/egg_laying.md)
