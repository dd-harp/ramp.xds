# Artzy-Randrup et al. (2015): model equations

Source: Artzy-Randrup Y, Dobson AP, Pascual M. *Synergistic and
antagonistic interactions between bednets and vaccines in the control of
malaria.* PNAS 112(10):3014-3019. [DOI:
10.1073/pnas.1409467112](https://doi.org/10.1073/pnas.1409467112).

Local appendix:
[pnas.1409467112.sapp.pdf](https://dd-harp.github.io/pnas.1409467112.sapp.pdf).

The generalized model is on PDF page 4 of the appendix: eight human
states per age group, plus susceptible and infectious mosquitoes. The
equations below were checked against a rendered image of that page
because automatic text extraction scrambled fractions and subscripts.

This is an algebraically equivalent transcription using shorthand, not a
verbatim reproduction of the page’s layout. Potentially questionable
terms have been kept as printed and are flagged afterward.

## Notation and transmission terms

For each age group (i=1,,n), let

\[ S_i, I_i, R_i, A_i \]

denote fully susceptible, clinically infected, partially immune, and
asymptomatically infected hosts. Their vaccinated counterparts are

\[ V\_{S,i}, V\_{I,i}, V\_{R,i}, V\_{A,i}. \]

Define the mosquito-to-human infection pressure for host state (X) by

\[ *{X,i} = (1-b+b),* {MH,X(i)}M_I, X{S,R,V_S,V_R}. \]

Define the human-to-mosquito infection pressure by

\[ *M = (1-b+b)* {j{I,A,V_I,V_A}} *{i=1}^{n} j_i,*{HM,j(i)}, \]

and the mosquito mortality term by

\[ d_M=\_M+b(1-). \]

Here, (K\_{X,i}) denotes the demographic and aging term defined below.

## Unvaccinated hosts

\[ \\\[\begin{aligned} \dot S_i={}& \mathcal K\_{S,i} -\lambda\_{S,i}S_i
+(1-\pi_i)\sigma\_{I(i)}I_i -\nu\_{S(i)}S_i +\omega\_{S(i)}V\_{S,i}
+\delta_iR_i, \\\\\[3pt\] \dot I_i={}& \mathcal K\_{I,i}
+\lambda\_{S,i}S_i -\sigma\_{I(i)}I_i, \\\\\[3pt\] \dot R_i={}& \mathcal
K\_{R,i} -\lambda\_{R,i}R_i +\pi_i\sigma\_{I(i)}I_i +\sigma\_{A(i)}A_i
-\nu\_{R(i)}R_i +\omega\_{R(i)}V\_{R,i} -\delta_iR_i, \\\\\[3pt\] \dot
A_i={}& \mathcal K\_{A,i} +\lambda\_{R,i}R_i -\sigma\_{A(i)}A_i.
\end{aligned}\\\]

\]

The recovery terms imply that (\_i) is the fraction of clinically
infected, unvaccinated hosts who enter the partially immune state upon
clearance; the remainder return to full susceptibility.

## Vaccinated hosts

\[ \\\[\begin{aligned} \dot V\_{S,i}={}& \mathcal K\_{V_S,i}
-\lambda\_{V_S,i}V\_{S,i} +\nu\_{S(i)}S_i -\omega\_{S(i)}V\_{S,i}
+\delta_iV\_{R,i}, \\\\\[3pt\] \dot V\_{I,i}={}& \mathcal K\_{V_I,i}
+\lambda\_{V_S,i}V\_{S,i} -\sigma\_{I(i)}V\_{I,i}, \\\\\[3pt\] \dot
V\_{R,i}={}& \mathcal K\_{V_R,i} -\lambda\_{V_R,i}V\_{R,i}
+\sigma\_{I(i)}V\_{I,i} +\sigma\_{A(i)}V\_{A,i} +\nu\_{R(i)}R_i
-\omega\_{R(i)}V\_{R,i} -\delta_iV\_{R,i}, \\\\\[3pt\] \dot V\_{A,i}={}&
\mathcal K\_{V_A,i} +\lambda\_{V_R,i}V\_{R,i} -\sigma\_{A(i)}V\_{A,i}.
\end{aligned}\\\]

\]

## Mosquitoes

\[ \\\[\begin{aligned} \dot M_S &= B_M-d_MM_S-\lambda_MM_S,\\\\ \dot M_I
&= \lambda_MM_S-d_MM_I. \end{aligned}\\\]

\]

Thus, this formulation has no exposed mosquito compartment or explicit
extrinsic-incubation delay: infection moves mosquitoes directly from
(M_S) to (M_I).

## Demography and aging

For the youngest age group:

\[ K\_{S,1} = B_H-S_1(*{1,2}+*{S(1)}), \]

and for every other host state (j),

\[ K\_{j,1} = -j_1(*{1,2}+*{j(1)}). \]

For intermediate age groups (i=2,,n-1):

\[ K\_{j,i} = j\_{i-1}*{i-1,i} -j_i(*{i,i+1}+\_{j(i)}). \]

For the oldest age group, the appendix prints:

\[ K\_{j,n} = j\_{n-1}*{n-1,n} -j_n*{j(n-1)}. \]

Here (j) ranges over all eight host states, except that the youngest
susceptible state has its separate birth-input expression.

## Important details to resolve before implementing

These are issues in the printed specification, not extraction failures.

### 1. Oldest-age mortality index

The final demographic expression uses (*{j(n-1)}), rather than the
apparently expected (*{j(n)}). It is preserved above; it looks like a
typographical error.

### 2. Different recovery routing for vaccinated hosts

Unvaccinated clinical infections split between (S_i) and (R_i) using
(*i). Vaccinated clinical infections all recover into (V*{R,i}), with no
corresponding (\_i) split. This matters particularly for age groups
assumed unable to acquire protective immunity.

### 3. Vaccine waning occurs only in uninfected states

The printed equations include (V_SS) and (V_RR), but no waning
transitions out of (V_I) or (V_A). That is a substantive modeling choice
if implemented literally.

### 4. Insecticidal mortality notation varies

The equations use (), while the parameter table and bednet prose use ()
for the probability of mosquito death following a net encounter.

### 5. The bednet prose and equation factors need reconciliation

Page 5 describes biting on an unprotected host using

\[ (1+), \]

whereas the population equations use

\[ (1-b+b). \]

These are not identical quantities; translating between them requires
being explicit about whether the rate is conditional on being
unprotected or averaged over the population.

## Conclusion

The model can be transcribed reliably, but the specification details
above should be resolved before treating it as an unambiguous
implementation recipe.
