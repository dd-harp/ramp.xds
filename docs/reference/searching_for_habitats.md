# Searching for Aquatic Habitats

Mosquitoes have adult and aquatic phases

Each modeled aquatic habitat is assigned a *search weight* \\((w_i)\\),
a measure of how easily it is found by an adult mosquito searching for
habitats to lay eggs. [Habitat
availability](https://dd-harp.github.io/ramp.xds/reference/habitat_availability.md)
in the \\(j^{th}\\) patch is the sum of the search weights in that
patch: \$\$Q_j = \sum\_{i \in j} w_i\$\$

The search weights are used to allocate eggs laid by mosquitoes among
patches: if \\(w_i\\) is the search weight for the \\(i^{th}\\) habitat
in the \\(j^{th}\\) patch, and \\(Q_j\\) is the sum of all the search
weights for the aquatic habitats in the \\(j^{th}\\) patch, then of the
eggs laid in modeled aquatic habitats, it gets a fraction
\$\$\frac{\textstyle w_i}{\textstyle Q_j}\$\$

In some models, the absolute value of the search weight is arbitrary, so
only relative values matter. In other models, oviposition and emigration
rates can be computed as a functional response to habitat availability,
so the absolute value is also meaningful.

## Multiplicity

If there are several aquatic habitats in a patch that are essentially
identical, the user can set
[`habitat_multiplicity`](https://dd-harp.github.io/ramp.xds/reference/habitat_multiplicity.md)
\\(m\>1\\), and each equation represents the dynamics for a class of
habitats.

If \\(m_i\>1\\) then the total search weight for that class is \\(m_i
w_i\\), and a searching mosquito will find a habitat of that class with
propensity \$\$\frac{\textstyle {m_i w_i}}{\textstyle Q_j}.\$\$
