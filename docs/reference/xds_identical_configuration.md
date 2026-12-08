# Compare **xds** model configurations

Compare the current structure, modules, parameters, and configured ports
of two **xds** model objects. The comparison uses the objects
themselves, not their logs, and does not replay setup calls or run the
models.

## Usage

``` r
xds_identical_configuration(xds_obj1, xds_obj2)
```

## Arguments

- xds_obj1:

  an **`xds`** model object

- xds_obj2:

  an **`xds`** model object

## Value

`TRUE` if the configurations match, otherwise `FALSE`

## Details

Logs, outputs, analysis, computed terms, egg-laying caches, state
indices, and module initial conditions are excluded. Cached bionomic
values (`*_t`), net effect sizes (`es_*`), and the derived `Omega` and
`Upsilon` matrices are excluded for the core mosquito ports. Their
stored port configurations are still compared.

All other fields, including model names and module classes, are compared
exactly, with no numerical tolerance. Named list field order is ignored.
Functions are compared by code and the values of referenced bindings in
their enclosing environments, including captured helper functions.
Unused local bindings are ignored. This is a structural comparison, not
a proof of mathematical equivalence; dynamically looked-up bindings
cannot be inferred from function code. Active bindings in captured
environments are not supported.

## See also

[xds_setup_from_log](https://dd-harp.github.io/ramp.xds/reference/xds_setup_from_log.md),
[xds_solve](https://dd-harp.github.io/ramp.xds/reference/xds_solve.md)
