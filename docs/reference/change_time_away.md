# Change time away

Validate the `time_away` vector, set it as a static port value for the
\\(i^{th}\\) host species, and trigger updates for the `XY` interface.

## Usage

``` r
change_time_away(time_away, xds_obj, i = 1)
```

## Arguments

- time_away:

  a time away vector

- xds_obj:

  an **`xds`** model object

- i:

  the host species index

## Value

an **`xds`** model object

## Note

Time away is a
[port](https://dd-harp.github.io/ramp.xds/reference/xds_info_port.md).
Use
[setup_time_away](https://dd-harp.github.io/ramp.xds/reference/setup_time_away.md)
to modify `time_away`

## See also

[time_away](https://dd-harp.github.io/ramp.xds/reference/time_away.md),
[check_time_away](https://dd-harp.github.io/ramp.xds/reference/check_time_away.md),
[setup_time_away](https://dd-harp.github.io/ramp.xds/reference/setup_time_away.md),
[get_time_away](https://dd-harp.github.io/ramp.xds/reference/get_time_away.md),
[travel_malaria](https://dd-harp.github.io/ramp.xds/reference/travel_malaria.md),
[malaria_importation](https://dd-harp.github.io/ramp.xds/reference/malaria_importation.md)
