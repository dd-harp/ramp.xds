

#' Configure optional cumulative infectious biting
#'
#' Set cumulative infectious biting for one vector species. This is the
#' low-level simulation configuration setter; analysis-facing enable/disable
#' functions belong to **ramp.qa**. The setting is recorded in the setup log
#' and can be replayed without loading **ramp.qa**.
#'
#' @param xds_obj an **`xds`** model object
#' @param enabled a single logical value
#' @param s the vector species index
#' @return An **`xds`** model object with the setting and initial values updated.
#' @keywords internal
#' @export
set_fqZ_accumulation <- function(xds_obj, enabled=FALSE, s=1) {
  if (!.xds_log_active(xds_obj, "set_fqZ_accumulation")) {
    return(.with_xds_log(
      "set_fqZ_accumulation", list(xds_obj=xds_obj, enabled=enabled, s=s),
      set_fqZ_accumulation
    ))
  }
  .check_fqZ_species(xds_obj, s)
  if (!is.logical(enabled) || length(enabled) != 1L || is.na(enabled)) {
    stop("enabled must be a single non-missing logical value.")
  }
  if (enabled && !inherits(xds_obj$MY_obj[[s]], "SI")) {
    stop("Infectious-bite accumulation currently supports only the SI module.")
  }
  xds_obj$MY_obj[[s]]$accumulate_fqZ <- .make_accumulate_fqZ(enabled)
  if (enabled) {
    xds_obj$MY_obj[[s]]$inits <- c(
      xds_obj$MY_obj[[s]]$inits[c("M", "P", "Y")],
      fqZ_inits(xds_obj, s)
    )
  } else {
    xds_obj$MY_obj[[s]]$inits$cum_fqZ <- NULL
  }
  xds_obj
}

.check_fqZ_species <- function(xds_obj, s) {
  if (!is.numeric(s) || length(s) != 1L || is.na(s) ||
      !is.finite(s) || s != floor(s) || s < 1 ||
      s > length(xds_obj$MY_obj)) {
    stop("s must identify an existing vector species.")
  }
}

.make_accumulate_fqZ <- function(enabled=FALSE) {
  structure(enabled, class=if (enabled) "accumulate_fqZ_on" else "accumulate_fqZ_off")
}

fqZ_inits <- function(xds_obj, s) {
  if (inherits(xds_obj$MY_obj[[s]]$accumulate_fqZ, "accumulate_fqZ_on")) {
    return(list(cum_fqZ=rep(0, xds_obj$nPatches)))
  }
  list()
}

.fqZ_indices <- function(xds_obj, s, max_ix) {
  if (inherits(xds_obj$MY_obj[[s]]$accumulate_fqZ, "accumulate_fqZ_on")) {
    return(seq.int(max_ix + 1L, length.out=xds_obj$nPatches))
  }
  integer(0)
}

#' Conditional infectious-biting accumulator derivative
#'
#' Dispatch on the accumulator configuration for the selected vector species.
#' Enabled accumulation returns [F_fqZ]; disabled accumulation contributes no
#' entries to the module derivative vector. A missing configuration in a legacy
#' model is treated as disabled.
#'
#' @inheritParams F_fqZ
#' @return A numeric vector of length `nPatches` when enabled, or `numeric(0)`.
#' @keywords internal
#' @export
fqZ <- function(t, y, xds_obj, s) {
  configuration <- xds_obj$MY_obj[[s]]$accumulate_fqZ
  if (is.null(configuration)) configuration <- .make_accumulate_fqZ()
  UseMethod("fqZ", configuration)
}

#' @rdname fqZ
#' @export
fqZ.accumulate_fqZ_on <- function(t, y, xds_obj, s) {
  F_fqZ(t, y, xds_obj, s)
}

#' @rdname fqZ
#' @export
fqZ.accumulate_fqZ_off <- function(t, y, xds_obj, s) {
  numeric(0)
}
