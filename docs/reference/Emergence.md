# Compute emerging adults

- \\(\Lambda\\) or `Lambda`:

  the number of adults emerging in each patch, per day

Compute the number of emergent adults, per patch.

## Usage

``` r
Emergence(t, y, xds_obj)
```

## Arguments

- t:

  time

- y:

  dependent variables

- xds_obj:

  an **`xds`** model object

## Value

an **`xds`** model object

## Note

The number of emerging adults is stored as `xds_obj$terms$Lambda[[s]]`

## Emergence

Adult mosquitoes break out of their pupal case and emerge from aquatic
habitats:

- for discrete-time systems, \\(\alpha\\) is the number that emerged on
  a day, per habitat

- for differential equations, \\(\alpha\\) is the rate, per habitat, per
  day

- \\(\alpha\\) is computed by an **L**-component function
  \\(F\_\alpha\\) or
  [`F_emerge`](https://dd-harp.github.io/ramp.xds/reference/F_emerge.md)

The variables in **L** component represent either a single habitat, or
if \\(m\>1\\), a set of \\(m\\) identical habitats (see
[habitat_multiplicity](https://dd-harp.github.io/ramp.xds/reference/habitat_multiplicity.md))

The dynamical term describing adult mosquitoes, per patch, is computed
and stored. It is

- a number (`Lambda` or \\(\Lambda\\)) for discrete time systems

- rate (`Lambda` or \\(\Lambda\\)) for sytems of differential equations

It computed by getting \\(\alpha\\): \$\$\alpha=F\_\alpha(t, y, ...)\$\$
The total emerging from each class of habitats is \$\$m \odot \alpha\$\$
The number of emerging adults, per patch, is summed by taking a dot
product with the habitat matrix \\((\mathbf N)\\): \$\$\Lambda =
\mathbf{N} \cdot (m \odot \alpha)\$\$

## See also

[xds_info_interfaces](https://dd-harp.github.io/ramp.xds/reference/xds_info_interfaces.md)
