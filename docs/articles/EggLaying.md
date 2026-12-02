# Habitats & Mosquito Ecology

\
[`require`](https://rdrr.io/r/base/library.html)`(`[`ramp.xds`](https://dd-harp.github.io/ramp.xds/)`)`

![Figure — The ML interface as a diagram.](xds_egg_laying.drawio.png)

**Figure** — The **ML** interface as a diagram.

------------------------------------------------------------------------

## The Habitat Matrix

The **ML**-interface handles aquatic habitats, including egg laying by
adult mosquitoes and emergence from aquatic habitats. During basic
setup, the interface is configured by passing a `habitat_membership`
vector, which gives the index of the patch in which each modeled habitat
is found. `habitat_multiplicity` optionally specifies how many identical
physical habitats each modeled habitat represents.

For example, one modeled habitat in patch 1 can represent three
identical physical habitats, while a second modeled habitat in patch 2
represents one:

\
`model`` ``<-`` `[`xds_setup`](https://dd-harp.github.io/ramp.xds/reference/xds_setup.md)`(`\
`  nPatches ``=`` ``2``,`\
`  habitat_membership ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``2``)``,`\
`  habitat_multiplicity ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``3``, ``1``)`\
`)`

From the habitat_membership vector, the software creates and stores the
*habitat matrix* \\(\mathbf N\\): if the \\(i^{th}\\) habitat is in the
\\(j^{th}\\) patch then the \\(i,j^{th}\\) element of \\(\textbf{N}\\)
is 1, and otherwise it is zero.

For example:

\
`habitat_membership`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``,``1``,``1``,``2``,``2``)`\
`ramp.xds``::`[`make_habitat_matrix`](https://dd-harp.github.io/ramp.xds/reference/make_habitat_matrix.md)`(``3``, ``habitat_membership``)`` ``->`` ``N`\
`N`

    ##      [,1] [,2] [,3] [,4] [,5]
    ## [1,]    1    1    1    0    0
    ## [2,]    0    0    0    1    1
    ## [3,]    0    0    0    0    0

Sums are done as dot products: for example, emerging adults from the
habitats (\\(\alpha\\)) are aggregated by patch and added to the adult
mosquito population. \\\[\Lambda = \mathbf{N} \cdot (m \odot \alpha)\\\]
The **MY** component uses \\(\Lambda\\) to model recruitment.

## Searching

**Egg Laying** in aquatic habitats is assumed to the outcome of
searching, and searching for aquatic habitats is something adult
mosquitoes do in the patches. To model searching we introduce the
habitat search weight \\(w,\\) and then we compute habitat availability:

- \\(w\\) — finding a habitat while searching within a patch is modeled
  with search weights \\(w.\\)

  - By default, the search weights are all set to 1.

  - Search weights can be changed using `setup_habitat_search_weights`.

- \\(Q\\) — Availability of habitats, per patch, is a simple sum: \\\[Q
  = \mathbf{N}\cdot w\\\]

\
`weights`` ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``,``2``,``7``,``.5``,``2``)`\
`Q`` ``<-`` ``N`[`%*%`](https://rdrr.io/r/base/matmult.html)` ``weights`\
`Q`

    ##      [,1]
    ## [1,] 10.0
    ## [2,]  2.5
    ## [3,]  0.0

- **Other Water** (\\(W\\)) — The term *habitats* is synonymous with
  *productive habitats,* or any habitat that could potentially foster
  development of mosquitoes from egg, through all larval instars and
  into the pupal stage. A variable is set up to model the availability
  of other water where eggs are laid, *bad habitats,* which includes any
  water where eggs are laid that would not produce adults.

  - By default, available bad habitat is set to 0.

  - Search weights can be changed using `setup_bad_habitats`.

- **Ovitraps** (\\(O\\)) — A variable `ovitraps` is also available to
  simulate traps that attract egg-laying mosquitoes.

  - By default, no ovitraps are available.

  - Search weights can be changed using `setup_ovitraps`.

- The fraction of eggs laid in one of the habitats is the availability
  of habitats in as a fraction of total availability of all water is the
  availability of habitats plus bad habitats or ovitraps:
  \\\[\frac{\textstyle{Q}}{\textstyle{Q + T + O}}\\\]

- \\(\nu\\) — the oviposition rate, the number of egg batches laid in
  each patch, per mosquito, per day, is a function of all available
  habitats and the availability of other things that compete with
  aquatic habitats for adult mosquito attention while egg laying:
  \\\[\nu = F\_\nu(Q+T+O)\\\]

- \\(\sigma\\) — the patch emigration rate can be computed using habitat
  availability (and the availability of other resources a mosquito
  needs): \\\[\sigma = F\_\sigma(Q+T+O)\\\]

We note that oviposition rates and patch emigration rates can be set up
without using the concept of searching.

### The Egg Laying Matrix

Having set up an interface to describe adult mosquito egg laying
behaviors, we must now use it to distribute the eggs laid by adults in
each patch among all the habitats.

- the fraction of eggs laid in the \\(j^{th}\\) patch by adults that go
  into the \\(i^{th}\\) habitat in that patch is \\(w_i/Q_j.\\) These
  are found in the laying matrix. To avoid divide by zero errors, we add
  a very small \\(\epsilon\\) when normalizing. Finally, we use
  \\(\left\<w\right\>\\) to denote a diagonal matrix made from the
  vector \\(w\\), and: \\\[U = \left(N \cdot \left\<w\right\>\right)^T
  \cdot \left\<\frac 1 {Q+ \epsilon} \right\>\\\]

\
`ramp.xds``::`[`make_U_matrix`](https://dd-harp.github.io/ramp.xds/reference/make_U_matrix.md)`(``weights``, ``N``, ``Q``)`

    ##      [,1] [,2] [,3]
    ## [1,]  0.1  0.0    0
    ## [2,]  0.2  0.0    0
    ## [3,]  0.7  0.0    0
    ## [4,]  0.0  0.2    0
    ## [5,]  0.0  0.8    0

### Habitat Multiplicity

To test habitat multiplicity, we set up a simple model with two
identical habitats in patch 1, computed independently and two identical
habitats in patch 2, computed as a class with multiplicity 2.

\
`hm`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``,``1``,``2``)`\
`mod`` ``<-`` `[`xds_setup_mosy`](https://dd-harp.github.io/ramp.xds/reference/xds_setup_mosy.md)`(``Lname``=``"basicL"``, MYname ``=`` ``"SI"``, nPatches ``=`` ``2``, habitat_membership ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``,``1``,``2``)``, habitat_multiplicity ``=`` ``hm``, searchQ ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``1``, ``1``)``)`\
`mod`` ``<-`` `[`xds_solve`](https://dd-harp.github.io/ramp.xds/reference/xds_solve.md)`(``mod``)`

We set G to an arbitrary number and use \\(\mathbf U\\) to distribute
them, and we see that they all get the same number of eggs:

\
`G`` ``<-`` `[`rep`](https://rdrr.io/r/base/rep.html)`(``10``, ``2``)`\
`U`` ``<-`` ``mod``$``habitats``$``laying_matrix``[[``1``]``]`\
`eta`` ``<-`` ``U`` `[`%*%`](https://rdrr.io/r/base/matmult.html)` ``G`\
`eta`

    ##      [,1]
    ## [1,]    5
    ## [2,]    5
    ## [3,]    5

the sum of eggs laid in the patches is the sum of the eggs laid in the
habitats.

\
[`abs`](https://rdrr.io/r/base/MathFun.html)`(`[`sum`](https://rdrr.io/r/base/sum.html)`(``G``)`` ``-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``eta``*``hm``)``)`` ``<`` ``1e-6`

    ## [1] TRUE
