## -----------------------------------------------------------------------------
library(ramp.xds)
ode_mod <- xds_setup(XHname = "SIS") 

## ----echo=F-------------------------------------------------------------------
#devtools::load_all()

## -----------------------------------------------------------------------------
dts_mod <- xds_setup(XHname = "SIS", xds= "dts") 

## -----------------------------------------------------------------------------
get_XH_pars(ode_mod)$r

## -----------------------------------------------------------------------------
mod1 <- xds_setup(XHname = "SIS", XHoptions = list(r=1/200))
get_XH_pars(mod1)$r

## -----------------------------------------------------------------------------
ode_mod <- change_XH_pars(ode_mod, options = list(r=1/100))
get_XH_pars(ode_mod)$r

## -----------------------------------------------------------------------------
H <- c(100, 500, 250)
nStrata <- length(H) 

## -----------------------------------------------------------------------------
b <- rep(0.55, nStrata) 
c <- rep(0.15, nStrata) 
r <- rep(1/200, nStrata)

## -----------------------------------------------------------------------------
Xo = list(b=b, c=c, r=r)

## -----------------------------------------------------------------------------
foi = c(1:3)/365 
eir <- foi/b 

## -----------------------------------------------------------------------------
I_eq = H*foi/(foi+r) 
I_eq

## -----------------------------------------------------------------------------
xds_setup_eir(eir, XHname="SIS", HPop=H, XHoptions = Xo) -> test_SIS_ode
xds_setup_eir(eir, XHname="SIS", HPop=H, XHoptions = Xo, xds="dts") -> test_SIS_dts

## -----------------------------------------------------------------------------
xds_solve(test_SIS_ode)-> test_SIS_ode
xds_solve(test_SIS_dts)-> test_SIS_dts

## ----fig.width=7, fig.height=4------------------------------------------------
clrs = viridisLite::turbo(5)[c(1,2,5)]
xds_plot_PR(test_SIS_ode, clr=clrs)
xds_plot_PR(test_SIS_dts, lty=2, clrs = rep("orange", 3), add=T)

## ----fig.width=7, fig.height=4------------------------------------------------
test_SIS <- change_XH_inits(test_SIS_ode, options = list(I=I_eq))
xds_solve(test_SIS)-> test_SIS 
xds_plot_PR(test_SIS, clr=clrs)

## -----------------------------------------------------------------------------
get_XH_orbits(test_SIS, 1) -> XH2
I_last <- tail(XH2$I, 1)
I_last

## -----------------------------------------------------------------------------
sum(tail(XH2$I, 1) - I_eq)

## ----fig.width=7, fig.height=4------------------------------------------------
test_SIS <- change_XH_inits(test_SIS, options = list(I=rep(0,3)))
xds_solve(test_SIS)-> test_SIS 
Itest = get_XH_orbits(test_SIS, 1)$I 
xds_plot_PR(test_SIS, clr=clrs)

## -----------------------------------------------------------------------------
t = get_XH_orbits(test_SIS, 1)$time
It = matrix(0, 366, 3)
ss = H*foi/(r+foi)
for(i in 1:3){
  It[,i] = H[i]*(1-exp(-(r[i]+foi[i])*t))*foi[i]/(foi[i]+r[i])
}

## -----------------------------------------------------------------------------
sum((It-Itest)^2) < 1e-6

