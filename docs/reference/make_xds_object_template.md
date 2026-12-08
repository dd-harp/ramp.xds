# Make an **`xds`** model object template

This function is called by
[xds_setup](https://dd-harp.github.io/ramp.xds/reference/xds_setup.md)
to create a structured **`xds`** model object template. The template has
configured interfaces, created stubs for the model objects, set up empty
ports, and created junctions. A template has set up all the basic
structural elements, but it has not configured any of the component
model objects.

## Usage

``` r
make_xds_object_template(
  xds = "xde",
  frame = "full",
  nPatches = 1,
  residence = 1,
  habitat_membership = 1,
  habitat_multiplicity = 1
)
```

## Arguments

- xds:

  selects the solver: `xde` for ordinary or delay differential
  equations, or `dts` for discrete-time systems.

- frame:

  model component subset

- nPatches:

  is the number of patches

- residence:

  the patch where each stratum resides

- habitat_membership:

  the patch where each modeled aquatic habitat is found

- habitat_multiplicity:

  the number of habitat replicates

## Value

an **`xds`** model object

## Details

This function sets up the interfaces and the core objects used by
**`ramp.xds`**.

Second, the function sets the values of the **structural parameters**:

- **`nPatches`** or \\(N_p\\) is the number of patches

- **`nHabitats`** or \\(N_q\\), the number of modeled aquatic habitats,
  is set to `length(habitat_membership)`

- **`nStrata`** or \\(N_h\\), the number of human/host population
  strata, is set to `length(residence)`

- **`nVectorSpecies`** or \\(N_s\\), the number of vector species is set
  to 1;

- **`nHostSpecies`** or \\(N_i\\), the number of host species is set to
  1;

Next, the function sets up egg-laying, blood-feeding, importation,
transmission, and exposure.

Next, the function sets up empty lists to hold the model objects for all
three dynamical components:

- `XH_obj`

- `MY_obj`

- `L_obj`

Finally, the function sets up some junctions.

The returned object includes an empty `log` list. Setup operations
append timestamped entries to this list; calls made inside an
`xds_setup*` function are nested under that function's entry.

## Note

First, the function sets up some short text strings (assigned to the
same `S3` class) to dispatch **cases** of `S3` functions:

- **`xds`** is either "xde" for differential equations or "dts" for
  discrete-time systems

- **`xde`** is either "ode" for ordinary differential equations, "dde"
  for delay differential equations, or "dts" for discrete-time systems

- **`frame`** is one of several cases:

  - "full" includes all three dynamical components: a human/host
    dynamical component, \\(\cal XH\\); an adult mosquito dynamical
    component, \\(\cal MYZ\\); and an aquatic mosquito dynamical
    component, \\(\cal L\\), in some form (possibly the trivial case)
    (see
    [`xds_setup()`](https://dd-harp.github.io/ramp.xds/reference/xds_setup.md))

  - "mosy" is for mosquito ecology models (see
    [`xds_setup_mosy()`](https://dd-harp.github.io/ramp.xds/reference/xds_setup_mosy.md)),
    including models without pathogen infection dynamics in mosquitoes

  - "aquatic" is for aquatic mosquito ecology models (see
    [`xds_setup_aquatic()`](https://dd-harp.github.io/ramp.xds/reference/xds_setup_aquatic.md)),
    forced by a function describing egg laying

  - "human" is for human/host infection dynamics (see
    [`xds_setup_human()`](https://dd-harp.github.io/ramp.xds/reference/xds_setup_human.md)),
    forced by the infective density of adult mosquitoes, \\(fqZ\\)

  - "eir" is for human/host cohort infection dynamics (see
    [`xds_setup_eir()`](https://dd-harp.github.io/ramp.xds/reference/xds_setup_eir.md)),
    forced by a function `F_eir`

- **`forcing`** is set to "none"

`xds` stands for an eXtensible Dynamical System

## See also

Related:
[xds_setup](https://dd-harp.github.io/ramp.xds/reference/xds_setup.md)
and
[setup_forcing_object](https://dd-harp.github.io/ramp.xds/reference/setup_forcing_object.md).
Illustrated in a vignette: [5-3-4
Example](https://dd-harp.github.io/ramp.xds/articles/ex_534.html)
