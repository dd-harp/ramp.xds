## ----message=FALSE, warning=FALSE---------------------------------------------
library(ramp.xds)
library(deSolve)
library(data.table)
library(ggplot2)

## ----echo=F-------------------------------------------------------------------
# devtools::load_all()

## -----------------------------------------------------------------------------
nHabitats <- 3
nPatches <- nHabitats
habitat_membership <- 1:nPatches
params <- make_xds_object_template("xde", "aquatic", nPatches,  habitat_membership, 1)

## -----------------------------------------------------------------------------
alpha <- c(10, 50, 20)
eta <- c(250, 500, 170)
psi <- 1/10
phi <- 1/12
L <- alpha/psi
theta <- (eta - psi*L - phi*L)/(L^2)
Lo = list(eta=eta, psi=psi, phi=phi, theta=theta, L=L)
MYZo = list(MYZm <- eta) 

## -----------------------------------------------------------------------------
params$eggs_laid = eta 
F_eta = function(t, pars){
  pars$eggs_laid
}

params = setup_L_obj("basicL", habitat_membership, params, options=Lo, s=1)
params = setup_MY_obj("trivialMY", params, options=MYZo, s=1)

params = make_indices(params)

## -----------------------------------------------------------------------------
xDE_aquatic = function(t, y, pars, F_eta) {
  pars$terms$eta[[1]] <- F_eta(t, pars)
  dL <- dLdt(t, y, pars, 1)
  return(list(c(dL)))
}

## -----------------------------------------------------------------------------
y0 <- get_inits(params, flatten=TRUE) 

out <- deSolve::ode(y = as.vector(unlist(y0)), times = seq(0,50,by=10), xDE_aquatic, parms = params, method = 'lsoda', F_eta = F_eta) 
out1 <- out

## ----out.width = "100%"-------------------------------------------------------
colnames(out)[params$L_obj[[1]]$ix$L_ix+1] <- paste0('L_', 1:params$nHabitats)

out <- as.data.table(out)
out <- melt(out, id.vars = 'time')
out[, c("Component", "Patch") := tstrsplit(variable, '_', fixed = TRUE)]
out[, variable := NULL]

ggplot(data = out, mapping = aes(x = time, y = value, color = Patch)) +
  geom_line() +
  theme_bw()

## -----------------------------------------------------------------------------
Lo = list(
  psi = 1/10, 
  phi = 1/12
)
alpha = c(10, 50, 20)
Lo$L = with(Lo, alpha/psi) 
Lo$theta = with(Lo, (eta - psi*L - phi*L)/(L^2))

## -----------------------------------------------------------------------------
Mo = list(MYZm = c(250, 500, 170))

## -----------------------------------------------------------------------------
xds_setup_aquatic(nHabitats=3, Lname = "basicL", Loptions = Lo, MYoptions = Mo) -> aqbasicL_xde
xds_solve(aqbasicL_xde, Tmax=50, dt=10)$output$orbits$deout -> out2
sum(abs(out1-out2)) == 0

