## ----warning=FALSE, message=FALSE---------------------------------------------
library(ramp.xds)
library(expm)
library(data.table)
library(ggplot2)
library(deSolve)

## ----echo=F-------------------------------------------------------------------
#devtools::load_all()

## ----habitat-membership-vector------------------------------------------------
habitat_membership = c(1,1,1,2,2)
habitat_membership

## ----nHabitats----------------------------------------------------------------
nHabitats = length(habitat_membership)
nHabitats

## ----residence vector---------------------------------------------------------
residence = c(2,2,3,3)
residence

## ----nStrata------------------------------------------------------------------
nStrata = length(residence)
nStrata

## ----nPatches-----------------------------------------------------------------
nPatches = 3

## ----make_habitat_matrix------------------------------------------------------
habitat_matrix = make_habitat_matrix(nPatches, habitat_membership)
habitat_matrix

## -----------------------------------------------------------------------------
as.vector(habitat_matrix %*% rep(1,5)) 

## ----make_residency_matrix----------------------------------------------------
residence_matrix = make_residence_matrix(nPatches, residence)
residence_matrix

## -----------------------------------------------------------------------------
as.vector(residence_matrix %*% rep(1,4)) 

## ----searchWtsQ---------------------------------------------------------------
searchWtsQ = c(7,2,1,8,2)
searchWtsQ

## ----F_Q----------------------------------------------------------------------
Q <- F_available_habitat(habitat_matrix, searchWtsQ)
Q

## ----make_U_matrix------------------------------------------------------------
O_matrix = make_U_matrix(searchWtsQ, habitat_matrix, Q)
O_matrix

## ----searchWtsH---------------------------------------------------------------
searchWtsH = c(1,1,1,1)

## ----human population density-------------------------------------------------
HPop <- c(10,90, 100, 900)

## ----TaR----------------------------------------------------------------------
TaR <- t(matrix(
 c(c(0.01,0.01,0.001,0.001),
  c(.95,.92,.04,.02),
  c(.04,.02,.959,.929)), 4, 3
))

## ----F_W----------------------------------------------------------------------
W <- F_W_available(searchWtsH, HPop, TaR)
W

## ----beta---------------------------------------------------------------------
F_beta(W, searchWtsH, TaR)

## ----L_obj--------------------------------------------------------------------
psi <- rep(1/8, nHabitats)
phi <- rep(1/8, nHabitats)
theta <- c(1/10, 1/20, 1/40, 1/100, 1/10) 

L_obj = make_L_obj_basicL(nHabitats, psi=psi, phi=phi, theta = theta)
L_obj$habitat_membership = habitat_membership

## ----MYZ parameters-----------------------------------------------------------
g <- rep(1/12, nPatches) 
sigma <- rep(1/12/2, nPatches) 
mu <- rep(0, nPatches) 
f <- 1/3 
q <- 0.9 
nu <- c(1/3,1/3,0)  
eip <- 12 
eggsPerBatch <- 30 

## -----------------------------------------------------------------------------
MYZo = list(g=g, sigma=sigma, mu=mu, f=f, q=q, nu=nu, eip=eip, eggsPerBatch=eggsPerBatch)

## ----Kmatrix------------------------------------------------------------------
Kmatrix <- t(matrix(
 c(c(-1, .6, .3), 
  c(.4, -1, .7), 
  c(.6, .4, -1)), 3, 3))

## ----Omega--------------------------------------------------------------------
Omega <- F_Omega_xde(g, sigma, mu, Kmatrix)

## ----Upsilon------------------------------------------------------------------
Upsilon <- expm::expm(-Omega*eip)

## ----MY_obj-------------------------------------------------------------------
MY_obj = make_MY_obj_macdonald(nPatches, MYZo) 
class(MY_obj) <- "macdonald"

## -----------------------------------------------------------------------------
names(MY_obj)

## ----X parameters-------------------------------------------------------------
r <- 1/200
b <- 0.55
c <- c(0.1, .02, .1, .02)

## ----XH_obj-------------------------------------------------------------------
XH_obj <- make_XH_obj_SIS(nStrata, list(), b, r, c)
XH_obj$residence = residence

## ----L0-----------------------------------------------------------------------
Linits <- list(
  L = rep(1, nHabitats)
)

## ----MYZ0---------------------------------------------------------------------
MYZinits = list(
  M = rep(100, nPatches),
  P = rep(10, nPatches),
  Y = rep(1, nPatches),
  Z = rep(0, nPatches)
)

## ----I0-----------------------------------------------------------------------
Xinits = list(I = as.vector(0.2*HPop), H=HPop)

## -----------------------------------------------------------------------------
xds_obj = make_xds_object_template("xde", "full", nPatches, habitat_membership, residence)

## -----------------------------------------------------------------------------
c(xds_obj$nHabitats, xds_obj$nPatches, xds_obj$nStrata)

## -----------------------------------------------------------------------------
get_habitat_matrix(xds_obj)

## -----------------------------------------------------------------------------
xds_obj$terms$Q

## -----------------------------------------------------------------------------
xds_obj$habitats$laying_matrix

## -----------------------------------------------------------------------------
xds_obj$L_obj = list() 
xds_obj$L_obj[[1]] = L_obj
xds_obj$MY_obj = list() 
xds_obj$MY_obj[[1]] = MY_obj 
xds_obj$XH_obj = list() 
xds_obj$XH_obj[[1]] = XH_obj 

## -----------------------------------------------------------------------------
xds_obj <- setup_L_inits(xds_obj, options=Linits, s=1)
xds_obj <- setup_MY_inits(xds_obj, options=MYZinits, s=1)
xds_obj <- setup_XH_inits(xds_obj, options=Xinits, i=1)

## -----------------------------------------------------------------------------
xds_obj = make_indices(xds_obj)

## ----change_habitat_weights---------------------------------------------------
xds_obj <- setup_habitat_search_weights(searchWtsQ, xds_obj)

## -----------------------------------------------------------------------------
xds_obj$terms$Q[[1]]

## -----------------------------------------------------------------------------
xds_obj$habitats$laying_matrix[[1]]

## ----change_TimeSpent---------------------------------------------------------
xds_obj$XH_obj[[1]]$timespent = TaR
xds_obj$XH_obj[[1]]$timespent_obj = make_static_obj
xds_obj <- setup_time_away("setup", xds_obj)
xds_obj <- setup_F_circadian("setup", xds_obj)

## -----------------------------------------------------------------------------
xds_obj$XH_obj[[1]]$timespent

## -----------------------------------------------------------------------------
xds_obj$XH_obj[[1]]$time_away=rep(0, 4)
get_time_away(xds_obj)

## -----------------------------------------------------------------------------

xds_obj <- compute_TaR(xds_obj,0)
xds_obj$terms$TaR

## ----change_blood_weights-----------------------------------------------------
xds_obj <- setup_blood_search_weights(searchWtsH, xds_obj)
xds_obj <- setup_other_blood_hosts(rep(0, nPatches), xds_obj)
xds_obj <- setup_blood_traps(rep(0, nPatches), xds_obj)
xds_obj <- setup_travel_eir("no_travel", xds_obj)
y0 <- get_inits(xds_obj)
xds_obj <- compute_WB(0, y0, xds_obj)

## -----------------------------------------------------------------------------
xds_obj$terms$W[[1]]

## ----change_K_matrix----------------------------------------------------------
xds_obj <- setup_Omega_obj("xde", "static", xds_obj, 1)
xds_obj <- setup_Upsilon_obj(xds_obj, 1, TRUE)
xds_obj <- setup_K_matrix(Kmatrix, xds_obj)
xds_obj$MY_obj[[1]]$K_matrix

## -----------------------------------------------------------------------------
get_Omega(xds_obj, 1) 

## -----------------------------------------------------------------------------
get_Upsilon(xds_obj, 1) 

## -----------------------------------------------------------------------------
xds_obj <- setup_demog_obj(xds_obj)
xds_obj <- setup_mass_treatment(xds_obj)

## -----------------------------------------------------------------------------
xds_obj <- make_indices(xds_obj)

## -----------------------------------------------------------------------------
y0 <- get_inits(xds_obj)
names(y0)

## -----------------------------------------------------------------------------
y0 = get_inits(xds_obj, flatten=TRUE)

## -----------------------------------------------------------------------------
out <- deSolve::dede(y = y0, times = seq(0, 735, by =15),
                    func = xde_derivatives, parms = xds_obj)
out1 <- out

## -----------------------------------------------------------------------------
out <- out1
colnames(out)[1] <- "time" 
colnames(out)[xds_obj$L_obj[[1]]$ix$L_ix+1] <- paste0('L_', 1:xds_obj$nHabitats)
colnames(out)[xds_obj$MY_obj[[1]]$ix$M_ix+1] <- paste0('M_', 1:xds_obj$nPatches)
colnames(out)[xds_obj$MY_obj[[1]]$ix$P_ix+1] <- paste0('P_', 1:xds_obj$nPatches)
colnames(out)[xds_obj$MY_obj[[1]]$ix$Y_ix+1] <- paste0('Y_', 1:xds_obj$nPatches)
colnames(out)[xds_obj$MY_obj[[1]]$ix$Z_ix+1] <- paste0('Z_', 1:xds_obj$nPatches)
colnames(out)[xds_obj$XH_obj[[1]]$ix$I_ix+1] <- paste0('X_', 1:xds_obj$nStrata)
out <- out[,-c(19:25)]

## ----out.width = "100%", echo=F-----------------------------------------------
out <- as.data.table(out)
out <- melt(out, id.vars = 'time')
out[, c("Component", "Stratification") := tstrsplit(variable, '_', fixed = TRUE)]

## ----out.width = "100%"-------------------------------------------------------
ggplot(data = out, mapping = aes(x = time, y = value, color = Stratification)) +
 geom_line() +
 facet_wrap(. ~ Component, scales = 'free') +
 theme_bw()

## -----------------------------------------------------------------------------
MYZo = list(
 g = rep(1/12, nPatches), sigma = rep(1/12/2, nPatches),
 mu = rep(0, nPatches),
 f = 1/3, q=0.9, nu=c(1/3,1/3,0),
 eggsPerBatch = 30, 
 eip = 12, 
 M = 100,  P = 10,  Y = 1, Z = 0 
)

## -----------------------------------------------------------------------------
Lo = list(
 L = 1,  
 psi = 1/8, phi = 1/8, 
 theta = c(1/10, 1/20, 1/40, 1/100, 1/10) 
) 

## -----------------------------------------------------------------------------
Xo = list(
 I = as.vector(0.2*HPop),
 r = 1/200,
 b = 0.55,
 c = c(0.1, .02, .1, .02)
)

## -----------------------------------------------------------------------------
xds_setup(MYname="macdonald", XHname="SIS", Lname="basicL", 
  nPatches = 3, HPop=c(10, 90, 100, 900), 
  habitat_membership=c(1,1,1,2,2), 
  MYoptions=MYZo, Koptions=Kmatrix, XHoptions=Xo, Loptions = Lo,
  residence=c(2,2,3,3), searchB=searchWtsH, 
  TSoptions=TaR, searchQ = c(7,2,1,8,2)) -> mod534

## -----------------------------------------------------------------------------
mod534 <- xds_solve(mod534, Tmax=735, dt=15)

## -----------------------------------------------------------------------------
mod534$outputs$deout -> out2

## -----------------------------------------------------------------------------
xds_plot_M(mod534, llty = c(1:3))

## -----------------------------------------------------------------------------
sum((tail(out2,1) - tail(out1, 1))^2)

## -----------------------------------------------------------------------------
approx_equal(tail(out2, 1), tail(out1,1), tol = 1e-5)

## ----eval=F, echo=F-----------------------------------------------------------
# rbind(head(out2, 1), head(out1,1))

## ----eval=F, echo=F-----------------------------------------------------------
# rbind(tail(out2, 1), tail(out1,1))

