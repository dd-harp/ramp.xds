# The `SIS` module for the **XH** component

`SIS` implements two generalized S-I-S compartmental models for malaria:

1.  a system of differential equations

2.  a discrete time system

Enhancements to the basic S-I-S model include:

- functions to model human demographic change;

- parameters to model treating and curing infections;

- functions to model mass treatment;

- support for progressive stratification

For a longer discussion, see the [SIS
Vignette](https://dd-harp.github.io/ramp.xds/articles/human_sis.html).

## Note

The force of infection is computed and stored by
[Exposure](https://dd-harp.github.io/ramp.xds/reference/Exposure.md) as
`FoI`.

After solving, the orbit of the variable \\(S=H-I\\) is computed and
attached.

The `SIS` module does not distinguish diagnostic methods.
[F_pfpr_by_lm](https://dd-harp.github.io/ramp.xds/reference/F_pfpr_by_lm.md),
[F_pfpr_by_rdt](https://dd-harp.github.io/ramp.xds/reference/F_pfpr_by_rdt.md),
and
[F_pfpr_by_pcr](https://dd-harp.github.io/ramp.xds/reference/F_pfpr_by_pcr.md)
are aliases for
[F_pr_obs](https://dd-harp.github.io/ramp.xds/reference/F_pr_obs.md) for
this module.

## State Variables

- `H`:

  the total human or host population density

- `I`:

  the density of infected humans or hosts

- `S=H-I`:

  the density of susceptible humans or hosts

## Dynamical Term

- \\(h\\) or `foi`:

  The force of infection

In the `SIS` module, there is no effect of pre-erythrocytic immunity, so
a constant fraction of infectious bites causes an infection: the
parameter is called \\(b.\\)

## Parameters

The parameters that are returned by
[get_XH_pars.SIS](https://dd-harp.github.io/ramp.xds/reference/get_XH_pars.SIS.md)
and also modifiable by
[change_XH_pars.SIS](https://dd-harp.github.io/ramp.xds/reference/change_XH_pars.SIS.md)
describe the dynamics or test positivity.

- `b`:

  the fraction of infective bites that would cause an infection

- `r`:

  clearance rate for infections

- `c`:

  the probability an infected person would infect a mosquito

- `rho` or \\(\rho\\):

  the fraction of incident infections that are treated and cured

- `sigma` or \\(\sigma\\):

  the rate that prevalent infections are treated and cured

- `q`:

  test positivity

## Infection Dynamics

The model for infection dynamics (**X**) assumes that infections clear
naturally at a constant per-capita rate \\(r\\).

The model also includes parameters and functions to model treating and
curing malaria infections:

- a fraction \\(\rho\\) of incident infections are treated and cured

- since incident infections are treated, the FoI is \\(h (1-\rho)\\)

- in addition, prevalent infections are treated and cured at the rate
  \\(\sigma\\)

- functions describe an increase in clearance caused by mass treatment,
  \\(\Xi(t)\\), a *shock* function

The total per-capita clearance rate from treatment is thus \\(\rho h +
\sigma + \Xi(t)\\)

After clearing, individuals are susceptible to infection.

## Demography

This model has no parameters or terms to describe disease-induced
mortality.

- [`Births`](https://dd-harp.github.io/ramp.xds/reference/Births.md) or
  \\(\mathbf{B}\\):

  the births function

- [`Deaths`](https://dd-harp.github.io/ramp.xds/reference/Deaths.md) or
  \\(\mathbf{D}\\):

  the deaths function

**Setup:**

The default is a constant population model: birth and death rates are
set to zero

- Use
  [setup_births](https://dd-harp.github.io/ramp.xds/reference/setup_births.md)
  to configure
  [`Births`](https://dd-harp.github.io/ramp.xds/reference/Births.md)

- Use
  [setup_deaths](https://dd-harp.github.io/ramp.xds/reference/setup_deaths.md)
  to configure
  [`Deaths`](https://dd-harp.github.io/ramp.xds/reference/Deaths.md)

Also, see
[xds_info_demographic_change](https://dd-harp.github.io/ramp.xds/reference/xds_info_demographic_change.md).

## ODE

**Demography** — Demographic changes (**H**) are given by the equation:

\$\$ dH/dt = \mathbf{B}(t,H) - \mathbf{D}(H)\$\$

**Infection Dynamics** — Infection dynamics (**X**) are described by:

\$\$ dI/dt = h(1-\rho)(H-I) - (r + \rho h + \sigma) I - \Xi(t) I -
\mathbf{D}(I) \$\$

## DTS

**Demography** — Demographic changes (**H**) are given by the equation:

\$\$ H_t = H\_{t-1} + \mathbf{B}(t,H\_{t-1}) - \mathbf{D}(H\_{t-1})\$\$

**Infection Dynamics** — \\(I_t\\) is updated in two steps: survival
first, and disease dynamics second: Let \\(\alpha = 1-e^{-h}\\).
\$\$\begin{array}{rl} I_s &= I\_{t-1} - \mathbf{D}(I\_{t-1}) \\\\ I_t &=
\alpha (1-\rho)(H_t-I_s) + e^{-(r + \rho h + \sigma + \Xi(t))} I_s
\end{array}\$\$

## Prevalence

- \\(x\\):

  True prevalence is \\(x = I/H\\)

- \\(x_q\\):

  Observed prevalence is \\(x_q = q x = q I/H\\)

## Infectiousness

The fraction of mosquitoes that become infected after blood feeding on
someone who is infectious is \\(c\\) so the fraction of mosquitoes that
would get infected is \\(cx.\\)

The infectious density of the human (host) population is \\(cI = cxH.\\)

## Mass Treatment

Mass treatment clears infections. At basic setup \\(\Xi(t)=0\\). To set
up mass treatment, see
[setup_mass_treatment](https://dd-harp.github.io/ramp.xds/reference/setup_mass_treatment.md).
Mass treatment is either:

- `mda(t)` or \\(\Xi(t)\\):

  mass drug administration

- `msat(t)` or \\(\Xi(t)\\):

  mass screen and treat

## See also

- [XH_module_list](https://dd-harp.github.io/ramp.xds/reference/XH_module_list.md)

- Basic Setup:
  [make_XH_obj_SIS](https://dd-harp.github.io/ramp.xds/reference/make_XH_obj_SIS.md),
  [setup_XH_obj.SIS](https://dd-harp.github.io/ramp.xds/reference/setup_XH_obj.SIS.md)

- Dynamics:
  [dXHdt.SIS](https://dd-harp.github.io/ramp.xds/reference/dXHdt.SIS.md),
  [Update_XHt.SIS](https://dd-harp.github.io/ramp.xds/reference/Update_XHt.SIS.md)

- Parameters:
  [get_XH_pars.SIS](https://dd-harp.github.io/ramp.xds/reference/get_XH_pars.SIS.md),
  [change_XH_pars.SIS](https://dd-harp.github.io/ramp.xds/reference/change_XH_pars.SIS.md)

- Variables:
  [make_XH_inits_SIS](https://dd-harp.github.io/ramp.xds/reference/make_XH_inits_SIS.md),
  [get_XH_inits](https://dd-harp.github.io/ramp.xds/reference/get_XH_inits.md),
  [change_XH_inits.SIS](https://dd-harp.github.io/ramp.xds/reference/change_XH_inits.SIS.md),
  [setup_XH_inits.SIS](https://dd-harp.github.io/ramp.xds/reference/setup_XH_inits.SIS.md)

- [The SIS
  Vignette](https://dd-harp.github.io/ramp.xds/articles/human_sis.html)
