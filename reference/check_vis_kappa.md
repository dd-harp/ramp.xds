# Check vis_kappa

Check that

- all elements are non-negative

- all elements are less than or equal to one

- `length(vis_kappa) == nP`

## Usage

``` r
check_vis_kappa(vis_kappa, nP)
```

## Arguments

- vis_kappa:

  net infectiousness of the visitor population

- nP:

  the number of patches

## See also

[visitor_infectiousness](https://dd-harp.github.io/ramp.xds/reference/visitor_infectiousness.md),
[change_vis_kappa](https://dd-harp.github.io/ramp.xds/reference/change_vis_kappa.md),
[setup_vis_kappa](https://dd-harp.github.io/ramp.xds/reference/setup_vis_kappa.md)
