# Recreate an **xds** model from its setup log

Rebuild an **xds** model by replaying the setup calls recorded in its
`log`. Constructor entries replay their nested component setup calls as
part of the constructor, while standalone component setup entries are
replayed in order.

Replay support covers `xds_setup*()`, component setup, static parameter
changes, and advanced port setup recorded in the log. Nested calls are
reproduced by their parent operation rather than replayed separately.
Changes made by other functions or direct field assignment are not
replayed. Random setup methods may produce different values because RNG
state is not yet recorded.

## Usage

``` r
xds_setup_from_log(xds_obj)
```

## Arguments

- xds_obj:

  an **`xds`** model object with a setup log

## Value

a newly constructed **`xds`** model object

## See also

[xds_identical_configuration](https://dd-harp.github.io/ramp.xds/reference/xds_identical_configuration.md)
