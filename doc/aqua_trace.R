## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----message=FALSE, warning=FALSE---------------------------------------------
library(ramp.xds)
library(MASS)
library(expm)
library(deSolve)
library(data.table)
library(ggplot2)

## ----echo=F-------------------------------------------------------------------
#devtools::load_all()

## ----model structure----------------------------------------------------------
nPatches <- 3
nHabitats <- 4
habitat_membership = c(1,2,3,3)
residence=1:3
HPop = 1000

## -----------------------------------------------------------------------------
calN <- matrix(0, nPatches, nHabitats)
calN[1,1] <- 1
calN[2,2] <- 1
calN[3,3] <- 1
calN[3,4] <- 1

calU <- matrix(0, nHabitats, nPatches)
calU[1,1] <- 1
calU[2,2] <- 1
calU[3:4,3] <- 0.5

## ----mosquito bionomics-------------------------------------------------------
f <- rep(0.3, nPatches)
q <- rep(0.9, nPatches)
g <- rep(1/20, nPatches)
sigma <- rep(1/10, nPatches)
mu <- rep(0, nPatches) 
eip <- 11
nu <- 1/2
eggsPerBatch <- 30

## -----------------------------------------------------------------------------
MYo = list(
  g=g, sigma=sigma, mu=mu, f=f, q=q, nu=nu, eggsPerBatch = eggsPerBatch
)

## -----------------------------------------------------------------------------
K_matrix <- diag(-1, nPatches) 
K_matrix[1, 2:3] <- c(0.2, 0.8)
K_matrix[2, c(1,3)] <- c(0.5, 0.5)
K_matrix[3, 1:2] <- c(0.7, 0.3)
K_matrix <- t(K_matrix)

Omega <- F_Omega_xde(g, sigma, mu, K_matrix)
Upsilon <- expm::expm(-Omega * eip)

Lambda <- c(5, 10, 8)

## -----------------------------------------------------------------------------
# equilibrium solutions
Omega_inv <- solve(Omega)

M_eq <- as.vector(Omega_inv %*% Lambda)
P_eq <- as.vector(solve(diag(f, nPatches) + Omega) %*% diag(f, nPatches) %*% M_eq)

# the "Lambda" for the dLdt model
alpha <- as.vector(ginv(calN) %*% Lambda)

## -----------------------------------------------------------------------------
xds_obj <- make_xds_object_template("xde", "mosy", nPatches, habitat_membership, residence)
xds_obj$nHabitats
xds_obj$nStrata
xds_obj$nPatches

## -----------------------------------------------------------------------------
xds_obj = setup_L_obj("trivialL", habitat_membership, xds_obj, options = list(Lambda = alpha), s=1)

## -----------------------------------------------------------------------------
xds_obj = setup_MY_obj("basicM", xds_obj, options=MYo, s=1)

## -----------------------------------------------------------------------------
xds_obj = setup_XH_obj("trivialXH", residence, xds_obj, options=list(H=HPop), i=1)

## -----------------------------------------------------------------------------
xds_obj = make_indices(xds_obj)

## -----------------------------------------------------------------------------
xds_obj$terms$kappa = list()
xds_obj$terms$kappa[[1]] = rep(0, nPatches)  

## -----------------------------------------------------------------------------
xds_obj <- setup_K_matrix(K_matrix, xds_obj)

## -----------------------------------------------------------------------------
y0 <- get_inits(xds_obj)
y0

## -----------------------------------------------------------------------------
tar <- get_residence_matrix(xds_obj)

## -----------------------------------------------------------------------------
xds_obj = setup_habitat_search_weights(rep(1,4), xds_obj) 
xds_obj = update_all_available_water(xds_obj)
xds_obj = update_U_matrix(xds_obj)

## -----------------------------------------------------------------------------
out <- deSolve::ode(y = get_inits(xds_obj, flatten=TRUE), times = seq(0,50, by=10), func = xde_derivatives, parms = xds_obj, method = 'lsoda')
out1 <- out

## ----out.width = "100%"-------------------------------------------------------
colnames(out)[xds_obj$MY_obj[[1]]$ix$M_ix+1] <- paste0('M_', 1:xds_obj$nPatches)
colnames(out)[xds_obj$MY_obj[[1]]$ix$P_ix+1] <- paste0('P_', 1:xds_obj$nPatches)

out <- as.data.table(out)
out <- melt(out, id.vars = 'time')
out[, c("Component", "Patch") := tstrsplit(variable, '_', fixed = TRUE)]
out[, variable := NULL]

ggplot(data = out, mapping = aes(x = time, y = value, color = Patch)) +
  geom_line() +
  facet_wrap(. ~ Component, scales = 'free') +
  theme_bw()

## -----------------------------------------------------------------------------
Lo = list(
  Lambda = alpha 
)

## -----------------------------------------------------------------------------
MYo = list(
  f = 0.3,
  q = 0.9,
  g = 1/20,
  sigma = 1/10,
  eip = 11,
  nu = 1/2,
  eggsPerBatch = 30,
  M=M_eq,
  P=P_eq
)

## -----------------------------------------------------------------------------
xds_setup_mosy(MYname = "basicM", Lname = "trivialL",
               nPatches = 3, habitat_membership = c(1,2,3,3), 
               MYoptions = MYo, Koptions = K_matrix, 
               HPop=HPop, Loptions = Lo)->mosy1

## -----------------------------------------------------------------------------
xds_solve(mosy1,Tmax=50,dt=10)$outputs$deout -> out2

## -----------------------------------------------------------------------------
sum(abs(out2-out1))

