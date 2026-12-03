## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----message=FALSE, warning=FALSE---------------------------------------------
library(ramp.xds)
library(deSolve)
library(viridisLite)

## ----echo=FALSE---------------------------------------------------------------
# devtools::load_all()

## -----------------------------------------------------------------------------
nStrata <- 3
H <- c(100, 500, 250)
residence = rep(1,3)
habitat_membership=1
xds_obj <- make_xds_object_template("xde", "eir", 1, habitat_membership, residence)

## -----------------------------------------------------------------------------
b <- 0.55
c1 <- 0.05
c2 <- 0.25
r1 <- 1/250
r2 <- 1/50

## -----------------------------------------------------------------------------
m2 <- rlnorm(3, .2, .5) 
h <- r2*m2
m1 <- h/r1
Xo = list(b = b, c1 = c1, c2 = c2, r1 = r1, r2 = r2, m1=m1, m2=m2, H=H)

## -----------------------------------------------------------------------------
eir <- h/b

## -----------------------------------------------------------------------------
xds_obj = setup_XH_obj("hMoI", residence, xds_obj, options=Xo, i=1)

## -----------------------------------------------------------------------------
xds_obj = setup_MY_obj("trivialMY", xds_obj, s=1)
xds_obj = setup_L_obj("trivialL", 1, xds_obj, s=1)

## -----------------------------------------------------------------------------
F_season = F_one
F_trend = F_one
F_shock = F_one

## -----------------------------------------------------------------------------
xds_obj$EIR_obj = list() 
xds_obj$EIR_obj$eir <- as.vector(eir)
xds_obj$EIR_obj$scale <- 1 
xds_obj$EIR_obj$F_season <- F_season
xds_obj$EIR_obj$F_trend <- F_trend
xds_obj$EIR_obj$F_shock <- F_shock

## -----------------------------------------------------------------------------
xds_obj$EIR_obj$F_age <- F_one
xds_obj$EIR_obj$season_par <- list() 
xds_obj$EIR_obj$trend_par<- list() 
xds_obj$EIR_obj$shock_par<- list() 
xds_obj$EIR_obj$age_par<- list() 
xds_obj$EIR_obj$bday <-0

## -----------------------------------------------------------------------------
xds_obj = make_indices(xds_obj)

## -----------------------------------------------------------------------------
y0 <- get_inits(xds_obj)
y0

## -----------------------------------------------------------------------------
xds_obj <- xds_solve(xds_obj) 
XH <- xds_obj$outputs$orbits$XH[[1]]
time <- xds_obj$outputs$time

## ----out.width = "100%"-------------------------------------------------------
clrs = turbo(5)
plot(time, XH$m1[,1], col = clrs[1], ylim = range(XH$m1), type = "l")
lines(time, XH$m1[,2], col = clrs[2])
lines(time, XH$m1[,3], col =clrs[5])
  
lines(time, XH$m2[,1], col = clrs[1], lty = 2)
lines(time, XH$m2[,2], col = clrs[2], lty=2)
lines(time, XH$m2[,3], col =clrs[5], lty=2)

## -----------------------------------------------------------------------------
xds_setup_eir(eir, XHname="hMoI", HPop=H, XHoptions = Xo) ->test_hMoI

## -----------------------------------------------------------------------------
xds_solve(test_hMoI)-> test_hMoI 
XH2 <- test_hMoI$outputs$orbits$XH[[1]]
sum((XH$m1-XH2$m1)^2)

