# Parsing ----

#' @title Parsing
#' @description
#' After solving a system of equations using [xds_solve], the outputs
#' are parsed.
#' 
#' Use `get_*_orbits` to inspect the orbits. 
#' 
#' @note The parsed outputs are attached to `xds_obj$outputs`.
#' `xds_obj$outputs` are overwritten each time
#' [xds_solve] is called.
#' 
#' @note **Internals:**
#' 
#' 1. Each module defines a method `parse_*_orbits`.
#' 
#' 2. [xds_solve] calls [parse_outputs] which calls `parse_*_orbits` for each component and for each species.
#' 
#' 3. Outputs are parsed and stored on the xds object as `xds_obj$outputs` 
#'     + `time` is stored as `xds_obj$outputs$time` 
#'     + the full output matrix is stored as `xds_obj$outputs$deout`
#'       alongside index maps stored at `outputs$orbits$<component>[[i]]$ix`.
#'       Keep the matrix and parsed outputs together when saving a trajectory.
#'       These maps do not snapshot parameters or module implementations.
#'     + the last state of the system is stored as `xds_obj$outputs$last_y`
#'     + several dynamical terms (`EIR`, `HBR`, `PR`, `fqZ`, `fqM`, `kappa`) are computed and attached as orbits
#'     + the state variables are extracted from the output matrix by name 
#'     + the terms and variables are attached as named lists to `xds_obj$outputs$orbits`.
#'        - `XH` holds parsed outputs for the **XH** component 
#'        - `MY` holds parsed outputs for the **MY** component 
#'        - `L` holds parsed outputs for the **L** component 
#'        - `V` holds parsed outputs for the auxiliary-variable modules
#'  
#' @name xds_info_parsing
NULL

# X 

#' @title Parse a state variable vector 
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @return a named [list]
#' @keywords internal
#' @export
parse_y <- function(y, xds_obj){

  vals = list()

  s = length(xds_obj$L_obj)
  if(s>0){
    vals$L = list()
    for(ix in 1:s)
      vals$L[[ix]] = get_L_vars(y, xds_obj, ix)
  }

  s = length(xds_obj$MY_obj)
  if(s>0){
    vals$MY = list()
    for(ix in 1:s)
      vals$MY[[ix]] = get_MY_vars(y, xds_obj, ix)
  }

  i = length(xds_obj$XH_obj)
  if(i>0){
    vals$XH  = list()
    for(ix in 1:i)
      vals$XH[[ix]] = get_XH_vars(y, xds_obj, ix)
  }
  return(vals)
}

#' @title Parse outputs after solving 
#' @param xds_obj an **`xds`** model object
#' @param outputs a [matrix] of orbits returned by deSolve
#' @return a named [list]
#' @keywords internal
#' @export
parse_orbits <- function(outputs, xds_obj){
  varslist = list()

  s = length(xds_obj$L_obj)
  if(s>0){
    varslist$L = list()
    for(ix in 1:s){
      varslist$L[[ix]] = parse_L_orbits(outputs, xds_obj, ix)
      varslist$L[[ix]]$ix = xds_obj$L_obj[[ix]]$ix
    }}
  

  s = length(xds_obj$MY_obj)
  if(s>0){
    varslist$MY = list()
    for(ix in 1:s){
      varslist$MY[[ix]]= parse_MY_orbits(outputs, xds_obj, ix)
      varslist$MY[[ix]]$ix = xds_obj$MY_obj[[ix]]$ix
    }
  }

  s = length(xds_obj$XH_obj)
  if(s>0){
    varslist$XH = list()
    for(ix in 1:s){
      varslist$XH[[ix]] = parse_XH_orbits(outputs, xds_obj, ix)
      varslist$XH[[ix]]$ix = xds_obj$XH_obj[[ix]]$ix
    }
  }

  s = length(xds_obj$V_obj)
  if(s>0){
    varslist$V = list()
    for(ix in 1:s){
      varslist$V[[ix]] = parse_V_orbits(outputs, xds_obj, ix)
      varslist$V[[ix]]$ix = xds_obj$V_obj[[ix]]$ix
    }
  }

  return(varslist)
}


#' @keywords internal
#' @export
#' @title Make Outputs
#' @param xds_obj an **`xds`** model object
#' @param de_vars the solutions [matrix]
#' @param tm the time
#' @return an **`xds`** model object
parse_outputs = function(xds_obj, de_vars, tm){
  UseMethod("parse_outputs", xds_obj$frame)
}

#' @keywords internal
#' @export
#' @title Make Outputs
#' @inheritParams parse_outputs
#' @return an **`xds`** model object
parse_outputs.full = function(xds_obj, de_vars, tm){
  xds_obj$outputs$time <- tm
  xds_obj$outputs$last_y <- tail(de_vars, 1)
  xds_obj$outputs$orbits <- parse_orbits(de_vars, xds_obj)
  for(i in 1:xds_obj$nHostSpecies) xds_obj = parse_XH_terms(xds_obj, i)
  for(s in 1:xds_obj$nVectorSpecies) xds_obj = parse_MY_terms(xds_obj, s)
  for(s in 1:xds_obj$nVectorSpecies) xds_obj = parse_L_terms(xds_obj, s)
  return(xds_obj)
}

#' @keywords internal
#' @export
#' @title Make Outputs
#' @inheritParams parse_outputs
#' @return an **`xds`** model object
parse_outputs.mosy = function(xds_obj, de_vars, tm){
  xds_obj$outputs$time <- tm
  xds_obj$outputs$last_y <- tail(de_vars, 1)
  xds_obj$outputs$orbits <- parse_orbits(de_vars, xds_obj)
  for(s in 1:xds_obj$nVectorSpecies) xds_obj = parse_MY_terms(xds_obj, s)
  for(s in 1:xds_obj$nVectorSpecies) xds_obj = parse_L_terms(xds_obj, s)
  return(xds_obj)
}

#' @keywords internal
#' @export
#' @title Make Outputs
#' @inheritParams parse_outputs
#' @return an **`xds`** model object
parse_outputs.aquatic = function(xds_obj, de_vars, tm){
  xds_obj$outputs$time <- tm
  xds_obj$outputs$last_y <- tail(de_vars, 1)
  xds_obj$outputs$orbits <- parse_orbits(de_vars, xds_obj)
  for(s in 1:xds_obj$nVectorSpecies) xds_obj = parse_L_terms(xds_obj, s)
  return(xds_obj)
}

#' @keywords internal
#' @export
#' @title Make Outputs
#' @inheritParams parse_outputs
#' @return an **`xds`** model object
parse_outputs.human = function(xds_obj, de_vars, tm){
  xds_obj$outputs$time <- tm
  xds_obj$outputs$last_y <- tail(de_vars, 1)
  xds_obj$outputs$orbits <- parse_orbits(de_vars, xds_obj)
  for(i in 1:xds_obj$nHostSpecies) xds_obj = parse_XH_terms(xds_obj, i)
  for(s in 1:xds_obj$nVectorSpecies) xds_obj = parse_MY_terms(xds_obj, s)
  return(xds_obj)
}

#' @keywords internal
#' @export
#' @title Make Outputs
#' @inheritParams parse_outputs
#' @return an **`xds`** model object
parse_outputs.eir = function(xds_obj, de_vars, tm){
  xds_obj$outputs$time <- tm
  xds_obj$outputs$last_y <- tail(de_vars, 1)
  xds_obj$outputs$orbits <- parse_orbits(de_vars, xds_obj)
  for(i in 1:xds_obj$nHostSpecies) xds_obj = parse_XH_terms(xds_obj, i)
  return(xds_obj)
}


#' @title Pull XH Terms
#'
#' @description Pull the stored values of the
#' EIR, HBR, and FoI, and compute NI.
#'
#' @param xds_obj an **`xds`** model object
#' @param i host species index
#'
#' @return an **`xds`** model object
#' @keywords internal
#' @export
parse_XH_terms <- function(xds_obj, i=1) {
  eir = c()
  hbr = c()
  foi = c()
  ni = c()
  x  = c()
  tm <- xds_obj$outputs$deout[,1]
  for(ix in 1:length(tm)){
    y_ix <- xds_obj$outputs$deout[ix,-1]
    xds_obj <- xds_compute_terms(tm[ix], y_ix, xds_obj)
    vars = get_XH_vars(y_ix, xds_obj, i)
    eir = rbind(eir, xds_obj$terms$EIR[[i]])
    hbr = rbind(hbr, xds_obj$terms$HBR[[i]])
    foi = rbind(foi, xds_obj$terms$FoI[[i]])
    x   = rbind(x, F_prevalence(vars, xds_obj$XH_obj[[i]]))
    ni  = rbind(ni, F_ni(vars, xds_obj$XH_obj[[i]]))
  }
  xds_obj$outputs$orbits$XH[[i]]$eir = eir
  xds_obj$outputs$orbits$XH[[i]]$hbr = hbr
  xds_obj$outputs$orbits$XH[[i]]$foi = foi
  xds_obj$outputs$orbits$XH[[i]]$ni = ni
  xds_obj$outputs$orbits$XH[[i]]$true_pr = x
  return(xds_obj)
}

#' @title Pull MY Terms
#'
#' @description Pull the stored values of the
#' Lambda, G, `fqZ`, `fqM`, and kappa.
#'
#' @param xds_obj an **`xds`** model object
#' @param s vector species index
#'
#' @return an **`xds`** model object
#' @keywords internal
#' @export
parse_MY_terms <- function(xds_obj, s=1) {

  Lambda = c()
  kappa = c()
  G = c()
  fqZ = c()
  fqM = c()

  tm <- xds_obj$outputs$deout[,1]
  for(ix in 1:length(tm)){
    y_ix <- xds_obj$outputs$deout[ix,-1]
    xds_obj <- xds_compute_terms(tm[ix], y_ix, xds_obj)
    vars = get_MY_vars(y_ix, xds_obj, s)
    Lambda = rbind(Lambda, xds_obj$terms$Lambda[[s]])
    kappa  = rbind(kappa, xds_obj$terms$kappa[[s]])
    G      = rbind(G, xds_obj$terms$G[[s]])
    fqZ    = rbind(fqZ, xds_obj$terms$fqZ[[s]])
    fqM    = rbind(fqM, F_fqM(tm[ix], y_ix, xds_obj, s))
  }
  xds_obj$outputs$orbits$MY[[s]]$fqZ=fqZ
  xds_obj$outputs$orbits$MY[[s]]$fqM=fqM
  xds_obj$outputs$orbits$MY[[s]]$G=G
  xds_obj$outputs$orbits$MY[[s]]$Lambda=Lambda
  xds_obj$outputs$orbits$MY[[s]]$kappa=kappa

  return(xds_obj)
}

#' @title Pull bionomic parameters
#'
#' @description Pull the stored values of the
#' baseline and modified values of parameters.
#' Note that the total effect size of control
#' is the ratio.
#'
#' @param xds_obj an **`xds`** model object
#' @param s vector species index
#'
#' @return an **`xds`** model object
#' @keywords internal
#' @export
parse_bionomics <- function(xds_obj, s=1) {
  ft = c()
  f = c()
  qt = c()
  q = c()
  gt = c()
  g = c()
  tm <- xds_obj$outputs$deout[,1]
  for(ix in 1:length(tm)){
    y_ix <- xds_obj$outputs$deout[ix,-1]
    xds_obj <- xds_compute_terms(tm[ix], y_ix, xds_obj)
    ft     = rbind(ft, xds_obj$MY_obj[[s]]$ft)
    f      = rbind(f, xds_obj$MY_obj[[s]]$f)
    qt     = rbind(qt, xds_obj$MY_obj[[s]]$qt)
    q      = rbind(q, xds_obj$MY_obj[[s]]$q)
    gt     = rbind(gt, xds_obj$MY_obj[[s]]$gt)
    g      = rbind(g, xds_obj$MY_obj[[s]]$g)
  }
  xds_obj$outputs$orbits$MY[[s]]$ft=ft
  xds_obj$outputs$orbits$MY[[s]]$f=f
  xds_obj$outputs$orbits$MY[[s]]$es_f=ft/f
  xds_obj$outputs$orbits$MY[[s]]$qt=qt
  xds_obj$outputs$orbits$MY[[s]]$q=q
  xds_obj$outputs$orbits$MY[[s]]$es_q=qt/q
  xds_obj$outputs$orbits$MY[[s]]$gt=gt
  xds_obj$outputs$orbits$MY[[s]]$g=g
  xds_obj$outputs$orbits$MY[[s]]$es_g=gt/g
  return(xds_obj)
}

#' @title Pull L Terms
#'
#' @description Pull the stored values of alpha and eta per modeled habitat.
#' Both terms are per physical copy.
#'
#' @param xds_obj an **`xds`** model object
#' @param s vector species index
#'
#' @return an **`xds`** model object
#' @keywords internal
#' @export
parse_L_terms <- function(xds_obj, s=1) {
  alpha = c()
  eta = c()
  tm <- xds_obj$outputs$deout[,1]
  for(ix in 1:length(tm)){
    y_ix <- xds_obj$outputs$deout[ix,-1]
    xds_obj <- xds_compute_terms(tm[ix], y_ix, xds_obj)
    vars = get_L_vars(y_ix, xds_obj, s)
    alpha = rbind(alpha, xds_obj$terms$alpha[[s]])
    eta   = rbind(eta, xds_obj$terms$eta[[s]])
  }
  xds_obj$outputs$orbits$L[[s]]$alpha = alpha
  xds_obj$outputs$orbits$L[[s]]$eta = eta
  return(xds_obj)
}
