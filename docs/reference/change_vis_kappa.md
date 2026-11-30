# Change the vis_kappa

Validate the `vis_kappa` vector, set it as a static port value for the
\\(s^{th}\\) vector species, and update net infectiousness.

## Usage

``` r
change_vis_kappa(vis_kappa, xds_obj, s = 1)
```

## Arguments

- vis_kappa:

  the net infectiousness of the visitor population

- xds_obj:

  an **`xds`** model object

- s:

  the vector species index

## Value

an **`xds`** model object

## Note

Visitor infectiousness is a
[port](https://dd-harp.github.io/ramp.xds/reference/xds_info_port.md).
Use
[setup_vis_kappa](https://dd-harp.github.io/ramp.xds/reference/setup_vis_kappa.md)
to modify `vis_kappa`.

## See also

[visitor_infectiousness](https://dd-harp.github.io/ramp.xds/reference/visitor_infectiousness.md),
[check_vis_kappa](https://dd-harp.github.io/ramp.xds/reference/check_vis_kappa.md),
[setup_vis_kappa](https://dd-harp.github.io/ramp.xds/reference/setup_vis_kappa.md),
[get_vis_kappa](https://dd-harp.github.io/ramp.xds/reference/get_vis_kappa.md),
[malaria_importation](https://dd-harp.github.io/ramp.xds/reference/malaria_importation.md)
