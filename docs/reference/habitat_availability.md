# Available habitats

- \\(Q\\):

  habitat availability

- \\(w\\):

  habitat search weights

- \\(m\\):

  habitat multiplicity

## Note

- \\(\left\|w\right\| = \left\|m\right\| =\\)`nHabitats`

- \\(\left\|Q\right\| =\\)`nPatches`

## Habitat Availability

Egg laying by adult mosquitoes was modeled as the outcome of *searching*
for aquatic habitats.

Each modeled habitat is assigned a per-copy *search weight* \\((w)\\)
and a multiplicity \\((m).\\)

Habitat availability in a patch is the sum of the multiplicity-weighted
search weights of all modeled habitats in that patch.

Habitat availability \\((Q)\\) is computed using the habitat matrix
\\((\mathbf{N})\\):

\$\$Q = \mathbf{N}\cdot (m \odot w)\$\$

- Patch emigration rates and egg laying rates by adult mosquitoes can be
  modeled as a functional response to habitat availability.

## See also

[habitat_matrix](https://dd-harp.github.io/ramp.xds/reference/habitat_matrix.md),
[laying_matrix](https://dd-harp.github.io/ramp.xds/reference/laying_matrix.md)
