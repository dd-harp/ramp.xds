## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----message=FALSE, warning=FALSE---------------------------------------------
library(ramp.xds)
library(expm)
library(deSolve)
library(data.table)
library(ggplot2)

## ----echo=F-------------------------------------------------------------------
# devtools::load_all()

## -----------------------------------------------------------------------------
nPatches <- 3
nStrata <- 3
nHabitats <- 3 

HPop = rep(1, nStrata)

f <- rep(0.3, nPatches)
q <- rep(0.9, nPatches)
g <- rep(1/20, nPatches)
sigma <- rep(1/10, nPatches)
mu <- rep(0, nPatches)
eip <- 12
nu <- 1/2
eggsPerBatch <- 30

## -----------------------------------------------------------------------------
MYo = list(f=f,q=q,g=g,sigma=sigma,mu=mu,eip=eip,nu=nu,eggsPerBatch=eggsPerBatch)

## -----------------------------------------------------------------------------
K_matrix <- diag(-1, nPatches) 
K_matrix[2:3, 1] <- c(0.2, 0.8)
K_matrix[c(1,3), 2] <- c(0.5, 0.5)
K_matrix[1:2, 3] <- c(0.7, 0.3)

## -----------------------------------------------------------------------------
Omega <- F_Omega_xde(g, sigma, mu, K_matrix)

## -----------------------------------------------------------------------------
Upsilon <- expm::expm(-Omega * eip)

## ----kappa & lambda-----------------------------------------------------------
kappa <- c(0.1, 0.075, 0.025)
Xo = list(kappa=kappa, H=HPop)
Lambda <- c(5, 10, 8)
Lo = list(Lambda=Lambda)

## ----steady states------------------------------------------------------------
Omega_inv <- solve(Omega)
M_eq <- as.vector(Omega_inv %*% Lambda)
P_eq <- as.vector(solve(diag(f, nPatches) + Omega) %*% diag(f, nPatches) %*% M_eq)
Y_eq <- as.vector(solve(diag(f*q*kappa) + Omega) %*% diag(f*q*kappa) %*% M_eq)
Z_eq <- as.vector(Omega_inv %*% Upsilon %*% diag(f*q*kappa) %*% (M_eq - Y_eq))

## -----------------------------------------------------------------------------
MYo$M=M_eq
MYo$P=P_eq
MYo$Y=Y_eq
MYo$Z=Z_eq

## -----------------------------------------------------------------------------
params <- make_xds_object_template("xde", "mosy", nPatches, 1:3, 1:3)
params <- setup_MY_obj("macdonald", params, options=MYo, s=1)
params <- setup_XH_obj("trivialXH", 1:3, params, options=Xo, i=1)
params <- setup_L_obj("trivialL", 1:3, params, options=Lo, s=1)

## -----------------------------------------------------------------------------
params = make_indices(params)

## -----------------------------------------------------------------------------
params <- change_K_matrix(K_matrix, params)

## -----------------------------------------------------------------------------
params$terms$Lambda[[1]] = Lambda
params$terms$kappa[[1]] = kappa 

## ----solve, out.width = "100%"------------------------------------------------
y0 = get_MY_inits(params, 1) 
y0 = as.vector(unlist(y0))
params <- MEffectSizes(0,y0,params, 1)

dMYdt_local = func=function(t, y, pars) {
  list(dMYdt(t, y, pars, 1))
}

out <- deSolve::dede(y = y0, times = 0:50, dMYdt_local, parms=params, 
                    method = 'lsoda') 
out1 <- out

## ----out.width = "100%"-------------------------------------------------------
out = out[, 1:13]
colnames(out)[params$MY_obj$M_ix+1] <- paste0('M_', 1:params$nPatches)
colnames(out)[params$MY_obj$P_ix+1] <- paste0('P_', 1:params$nPatches)
colnames(out)[params$MY_obj$Y_ix+1] <- paste0('Y_', 1:params$nPatches)
colnames(out)[params$MY_obj$Z_ix+1] <- paste0('Z_', 1:params$nPatches)

out <- as.data.table(out)
out <- melt(out, id.vars = 'time')
out[, c("Component", "Patch") := tstrsplit(variable, '_', fixed = TRUE)]
out[, variable := NULL]

ggplot(data = out, mapping = aes(x = time, y = value, color = Patch)) +
  geom_line() +
  facet_wrap(. ~ Component, scales = 'free') +
  theme_bw()

#| fig.alt: >
#|   Plottin orbits for the variables  

## -----------------------------------------------------------------------------
Xo = list(kappa =  c(0.1, 0.075, 0.025))

## -----------------------------------------------------------------------------
Lo = list(Lambda = c(5, 10, 8))

## ----using setup--------------------------------------------------------------
xds_setup(MYname = "macdonald", XHname = "trivialXH", Lname = "trivialL",
    nPatches=3, Koptions=K_matrix, habitat_membership = c(1:3), 
    residence = c(1:3), HPop = HPop,
    MYoptions = MYo, XHoptions = Xo, Loptions = Lo) -> MYeg

## ----xds_solve----------------------------------------------------------------
xds_solve(MYeg, Tmax=50, dt=1) -> MYeg 
out2 <- MYeg$outputs$orbits$deout
sum(abs(out1-out2))==0 

## -----------------------------------------------------------------------------
rbind(tail(out2,1)[1 + 1:12],
c(M_eq, P_eq, Y_eq, Z_eq))

