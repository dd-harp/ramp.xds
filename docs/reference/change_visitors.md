# Change the visitors

Validate the `visitors` vector, set it as a static port value for the
\\(s^{th}\\) vector species, and update the local fraction and
transmission terms.

## Usage

``` r
change_visitors(visitors, xds_obj, s = 1)
```

## Arguments

- visitors:

  the availability of visitors

- xds_obj:

  an **`xds`** model object

- s:

  the vector species index

## Value

an **`xds`** model object

## Note

Visitor availability is a
[port](https://dd-harp.github.io/ramp.xds/reference/xds_info_port.md).
Use
[setup_visitors](https://dd-harp.github.io/ramp.xds/reference/setup_visitors.md)
to modify `visitors`.

## See also

[visitor_availability](https://dd-harp.github.io/ramp.xds/reference/visitor_availability.md),
[check_visitors](https://dd-harp.github.io/ramp.xds/reference/check_visitors.md),
[setup_visitors](https://dd-harp.github.io/ramp.xds/reference/setup_visitors.md),
[get_visitors](https://dd-harp.github.io/ramp.xds/reference/get_visitors.md),
[malaria_importation](https://dd-harp.github.io/ramp.xds/reference/malaria_importation.md)
