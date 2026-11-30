# Change the travel eir

Validate the `travel_eir` vector and set it as a static port value for
the \\(i^{th}\\) host species.

## Usage

``` r
change_travel_eir(travel_eir, xds_obj, i = 1)
```

## Arguments

- travel_eir:

  a travel eir vector

- xds_obj:

  an **`xds`** model object

- i:

  the host species index

## Value

an **`xds`** model object

## Note

Travel EIR is a
[port](https://dd-harp.github.io/ramp.xds/reference/xds_info_port.md).
Use
[setup_travel_eir](https://dd-harp.github.io/ramp.xds/reference/setup_travel_eir.md)
to modify `travel_eir`.

## See also

[travel_eir](https://dd-harp.github.io/ramp.xds/reference/travel_eir.md),
[check_travel_eir](https://dd-harp.github.io/ramp.xds/reference/check_travel_eir.md),
[setup_travel_eir](https://dd-harp.github.io/ramp.xds/reference/setup_travel_eir.md),
[get_travel_eir](https://dd-harp.github.io/ramp.xds/reference/get_travel_eir.md),
[malaria_importation](https://dd-harp.github.io/ramp.xds/reference/malaria_importation.md)
