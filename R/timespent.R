# X


# Time Spent ----

#' @title Time Spent
#' 
#' @description
#' 
#' \describe{
#'   \item{\eqn{\Theta}}{time spent matrix}
#' }
#' 
#' @section Time-Spent Matrix: 
#' 
#' Some fraction of time is spent spent traveling, defined herein as time spent
#' outside of the patches, or *time away* (see [time_away]). The remainder of time is spent in one of the patches. 
#' The risk of exposure here computed with a 
#' *time spent matrix.* 
#' 
#' Let \eqn{N_p} denote the number of patches
#' and \eqn{N_h} the number of strata.
#' The time spent matrix, \eqn{\Theta}, is an \eqn{N_p \times N_h} matrix with the form:
#' \deqn{
#' {\Theta} =
#' \left[
#' \begin{array}{ccccc}
#' j=1&j=2&j=3&\cdots&j=N_h \\
#' \boxed{
#' \begin{array}{c}
#' {\theta}_{1,1} \\
#' {\theta}_{2,1} \\
#' {\theta}_{3,1} \\
#' \vdots \\
#' {\theta}_{N_p,1} \\
#' \end{array}}
#' &
#' \boxed{
#' \begin{array}{c}
#' {\theta}_{1,2} \\
#' {\theta}_{2,2} \\
#' {\theta}_{3,2} \\
#' \vdots \\
#' {\theta}_{N_p,2} \\
#' \end{array}}
#' &
#' \boxed{
#' \begin{array}{c}
#' {\theta}_{1,3} \\
#' {\theta}_{2,3} \\
#' {\theta}_{3,3} \\
#' \vdots \\
#' {\theta}_{N_p,3} \\
#' \end{array}}
#' &
#' \boxed{
#' \begin{array}{c}
#' \cdots \\
#' \cdots \\
#' \cdots \\
#' \ddots \\
#' \cdots
#' \end{array}}
#' &
#' \boxed{
#' \begin{array}{c}
#' {\theta}_{1,N_h} \\
#' {\theta}_{2,N_h} \\
#' {\theta}_{3,N_h} \\
#' \vdots \\
#' {\theta}_{N_p,N_h} \\
#' \end{array}}
#' \end{array}
#' \right]
#' }
#'
#' Each column describes the fraction of time spent by members of a single
#' population stratum in each patch *when not traveling,* so \eqn{\sum_i \theta_{i,j}\leq 1}.
#' The columns need not sum to one. If they do not, it implies 
#' that when a person *here* (in the patches), 
#' some time is spent in places where they are not at risk (*e.g.* in an office building). 
#' It is expected that most 
#' time is spent in the patch where
#' the stratum resides. 
#'
#'  
#' @seealso [setup_timespent], [time_away], [time_at_risk]
#' 
#' @name time_spent_matrix
#' @aliases xds_info_time_spent 
NULL


#' @title Check Time Spent Matrix
#' 
#' @description
#' Check that 
#' + there are `Np` rows and `Nh` columns
#' + all elements are non-negative
#' + the column sums are at most 1
#' 
#' @param TS a time spent matrix
#' @param Np the number of patches
#' @param Nh the number of population strata
#' 
#' @seealso [xds_info_time_spent]
#' @export
check_timespent_matrix = function(TS, Np, Nh){
  stopifnot(is.matrix(TS))
  stopifnot(TS>=0)
  stopifnot(dim(TS)==c(Np, Nh))
  cs <- colSums(TS)
  stopifnot(cs <= 1)
}

#' @title Change the time spent matrix
#' @description
#' Update the time spent matrix for the \eqn{i^{th}} host species, and 
#' trigger updates for the `XY` interface. 
#' 
#' @param timespent a time spent matrix
#' @param xds_obj an **`xds`** model object
#' @param i the host species index
#'
#' @return an **`xds`** model object
#' @export
change_timespent_matrix = function(timespent, xds_obj, i=1){
  if (!.xds_log_active(xds_obj, "change_timespent_matrix")) {
    return(.with_xds_log(
      "change_timespent_matrix", list(timespent=timespent, xds_obj=xds_obj, i=i), change_timespent_matrix
    ))
  }
  check_timespent_matrix(timespent, xds_obj$nPatches, xds_obj$nStrata[i])
  xds_obj$XH_obj[[i]]$timespent <- timespent
  xds_obj$XH_obj[[i]]$timespent_obj <- make_static_obj()
  xds_obj$XH_obj[[i]]$timespent_obj$timespent <- timespent
  
  y <- get_inits(xds_obj, flatten=TRUE)
  xds_obj <- compute_WB(0, y, xds_obj)
  xds_obj <- compute_local_frac(xds_obj)
  xds_obj <- compute_beta(0, y, xds_obj)
  xds_obj <- compute_EIR(0, y, xds_obj)
  xds_obj <- compute_kappa(0, y, xds_obj)
  return(xds_obj)
}


#' @title Set up a time spent matrix
#' 
#' @description Available methods are:
#' - `as_matrix` --- use a matrix provided
#' - `at_home` --- a fraction at home, or evenly among the rest (see [make_timespent_at_home])
#' - `xy` --- use patch locations and a kernel function (see [make_timespent_xy])
#'
#' If the first argument is a matrix, the `as_matrix` method is used.
#' 
#' @param name a matrix or setup function name
#' @param xds_obj an **`xds`** model object
#' @param i the host species index
#' @param options configuration options
#'
#' @return an **`xds`** model object
#' @seealso [time_spent_matrix]
#'
#' @export
setup_timespent = function(name, xds_obj, options = list(), i=1){
  if (!.xds_log_active(xds_obj, "setup_timespent")) {
    return(.with_xds_log(
      "setup_timespent", list(name=name, xds_obj=xds_obj, options=options, i=i), setup_timespent
    ))
  }
  if(is.matrix(name)) class(options) = "as_matrix"
  if(is.character(name)) class(options) = name
  UseMethod("setup_timespent", options)
}



#' @title Set up a time spent matrix
#'
#' @description If an options list is passed
#' as the first argument, then set 
#' + `TSname = name$name` 
#' + `options = name`
#' and call `setup_timespent(TSname, xds_obj, options, i)`
#'
#' @inheritParams setup_timespent
#'
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_timespent.list = function(name, xds_obj, options=list(), i=1){
  options = name
  TSname = name$name
  if(is.null(TSname)) TSname = "no_setup"
  xds_obj <- setup_timespent(TSname, xds_obj, options, i)
  return(xds_obj)
}

#' @title Set up the default time spent matrix
#' @description Store residence on the selected host module, initialize its
#' time spent matrix from the residence matrix, and initialize a static port.
#' Read the residence vector from `options$residence` and remove the temporary
#' top-level `xds_obj$residence`.
#' @inheritParams setup_timespent
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_timespent.setup = function(name, xds_obj, options = list(), i=1){
  stopifnot(with(options, exists("residence")))
  xds_obj$XH_obj[[i]]$residence = options$residence
  xds_obj$residence = NULL 
  res_mat <- get_residence_matrix(xds_obj, i)
  xds_obj$XH_obj[[i]]$timespent <- res_mat
  xds_obj$XH_obj[[i]]$timespent_obj <- make_static_obj()
  return(xds_obj)
}


#' @title Set up no time spent matrix 
#' @description Don't change anything 
#' @inheritParams setup_timespent
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_timespent.no_setup = function(name, xds_obj, options = list(), i=1){
  return(xds_obj)
}

#' @title Set up a time spent matrix
#' @description Implements the "at_home" case for [setup_timespent]. See [make_timespent_at_home]
#' @inheritParams setup_timespent
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_timespent.at_home = function(name, xds_obj, options = list(), i=1){
  residence = get_residence(xds_obj, i)
  timespent = make_timespent_at_home(xds_obj$nPatches, residence, options)
  xds_obj <- change_timespent_matrix(timespent, xds_obj, i)
  return(xds_obj)
}

#' @title Make a time spent matrix 
#' @description 
#' Construct a time spent matrix, where a fraction of time `at_home` is spent at home. 
#' 
#' The remaining time is divided equally among the other patches. 
#' 
#' An optional argument allows for some time to be spent `not_at_risk`
#' 
#' @seealso [setup_timespent]
#' 
#' @param nPatches is the number of patches
#' @param residence is the home patch for each stratum
#' @param options is a set of options that overrides the defaults
#' @param at_home is the fraction of time spent at home
#' @param not_at_risk is the fraction of time not at risk
#' @return a [matrix]
#' @export
make_timespent_at_home = function(nPatches, residence, options=list(), at_home=1, not_at_risk=0) {with(options,{
  nStrata = length(residence)
  away = ifelse(nPatches == 1, 0, (1-at_home-not_at_risk)/(nPatches-1))
  at_home = ifelse(nPatches == 1, 1-not_at_risk, at_home)
  timespent <- matrix(away, nPatches, length(residence))
  timespent[cbind(residence, c(1:nStrata))] <- at_home
  timespent = as.matrix(timespent)
  return(timespent)
})}

#' @title Set up a time spent matrix
#' @description 
#' Pass a pre-configured time spent matrix. If it passes 
#' the checks, it replaces the current timespent matrix.
#' 
#' If called with `name = "as_matrix"`, the time spent
#' matrix must be at `options$timespent_matrix` 
#' 
#' @inheritParams setup_timespent
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_timespent.as_matrix = function(name, xds_obj, options=list(), i=1){

  if(is.list(options)) 
    TS_matrix = options$timespent_matrix
  if(is.matrix(name))
    TS_matrix = name

  xds_obj <- change_timespent_matrix(TS_matrix, xds_obj, i)
  
  return(xds_obj)
}

#' @title Set up a time spent matrix
#' @description Implements [setup_timespent] from a set of xy coordinates
#' and a spatial kernel. See [make_timespent_xy]
#' @inheritParams setup_timespent
#' @return an **`xds`** model object
#' @keywords internal
#' @export
setup_timespent.xy = function(name, xds_obj, options=list(), i=1) {
  residence = get_residence(xds_obj, i)
  timespent = with(options, make_timespent_xy(xds_obj, xy, residence, stay, kern, options))
  xds_obj <- change_timespent_matrix(timespent, xds_obj, i)
  return(xds_obj)
}

#' @title Make a time spent matrix using location data
#' 
#' @description Build a time spent matrix from a set of patch locations
#' and a kernel function that weights by distance. 
#' 
#' @param xds_obj an **`xds`** model object
#' @param xy is the xy-locations of the patches
#' @param residence is the home patch for each stratum
#' @param stay is the fraction of time spent at home
#' @param kern is a function to compute time spent away from home
#' @param kopts options to pass to the kernel
#' @return a [matrix]
#' @seealso [setup_timespent]
#' @export
make_timespent_xy = function(xds_obj, xy, residence, stay, kern, kopts=list()) {
  nPatches = dim(xy)[1]
  nStrata = length(residence)
  stopifnot(length(stay)==nStrata)
  timespent = matrix(0, nPatches, nStrata)
  for(i in 1:nStrata){
    j = residence[i]
    dd = sqrt((xy[j,1] - xy[,1])^2 + (xy[j,2] - xy[,2])^2)
    wts = kern(dd, xds_obj, kopts)
    wts[j] = 0
    wts = (1-stay[i])*wts/sum(wts[-j])
    wts[j] = stay[i]
    timespent[,i] = wts
  }
  return(timespent)
}

#' @title Update the time spent Matrix
#' @description Port function for the time spent matrix, \eqn{\Theta}.
#' Dispatches on `class(xds_obj$XH_obj[[i]]$timespent_obj)`.
#' 
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @param i the species index
#' 
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_timespent <- function(t, y, xds_obj, i) {
  UseMethod("update_timespent", xds_obj$XH_obj[[i]]$timespent_obj)
}

#' @title Update timespent 
#' 
#' @description Return `xds_obj` unchanged for a static time spent port.
#' 
#' @inheritParams update_timespent
#' @return an **`xds`** model object
#' @export
#' @keywords internal
update_timespent.static <- function(t, y, xds_obj, i) {return(xds_obj)}


#' @title time spent
#'
#' @description Compute and store a 
#' time spent matrix 
#' 
#' @inherit time_spent description
#' 
#' @param t time
#' @param y dependent variables
#' @param xds_obj an **`xds`** model object
#' @param i the species index
#'
#' @return an **`xds`** model object
#' @keywords internal
#' @export
timespent = function(t, y, xds_obj, i){
  UseMethod("timespent", xds_obj$XH_obj[[i]]$timespent_obj)
}

#' @title Compute time spent
#' @description Return the time spent objects unmodified
#' @inheritParams timespent
#' @return an **`xds`** model object
#' @keywords internal
#' @export
timespent.static = function(t, y, xds_obj, i){
  return(xds_obj)
}

#' @title Get the Time Spent Matrix
#'
#' @param xds_obj an **`xds`** model object
#' @param i the host species index
#'
#' @return a [matrix]
#' @export
get_timespent_matrix = function(xds_obj, i=1){
  return(xds_obj$XH_obj[[i]]$timespent)
}
