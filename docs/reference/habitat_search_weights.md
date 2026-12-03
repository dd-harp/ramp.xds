# Habitat Search Weights

- \\(w\\) or `search_weights`:

  the search weights for aquatic habitats

Habitat search weights are used to model egg laying behaviors by adult
mosquitoes and *heterogeneous* egg laying among patches. This parameter
is configured as a
[port](https://dd-harp.github.io/ramp.xds/reference/xds_info_port.md) to
model habitat dynamics or effects of larval source management.

If [habitat
multiplicity](https://dd-harp.github.io/ramp.xds/reference/habitat_multiplicity.md)
\\((m)\\) is greater than one, then \\(w\\) is the search weight for
each member of a set of \\(m\\) habitats.

## Note

Use
[setup_habitat_search_weights](https://dd-harp.github.io/ramp.xds/reference/setup_habitat_search_weights.md)
for configuration.

## See also

- [get_habitat_search_weights](https://dd-harp.github.io/ramp.xds/reference/get_habitat_search_weights.md),
  [setup_habitat_search_weights](https://dd-harp.github.io/ramp.xds/reference/setup_habitat_search_weights.md)

- [habitat_availability](https://dd-harp.github.io/ramp.xds/reference/habitat_availability.md),
  [egg_laying](https://dd-harp.github.io/ramp.xds/reference/egg_laying.md)
