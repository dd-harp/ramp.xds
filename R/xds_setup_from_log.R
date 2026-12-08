.get_xds_log_call <- function(entry, name) {
  matches <- Filter(
    function(call) identical(call$name, name),
    entry$calls
  )
  if (length(matches) != 1L) {
    stop(
      "Expected exactly one '", name, "' call under '", entry$name,
      "', found ", length(matches), ".",
      call.=FALSE
    )
  }
  matches[[1]]
}

.constructor_arguments_from_log <- function(entry) {
  arguments <- entry$arguments

  if (identical(entry$name, "xds_setup")) {
    L_call <- .get_xds_log_call(entry, "setup_L_obj")
    MY_call <- .get_xds_log_call(entry, "setup_MY_obj")
    XH_call <- .get_xds_log_call(entry, "setup_XH_obj")
    XH_options <- XH_call$options
    arguments$Lname <- L_call$arguments$Lname
    arguments$Loptions <- L_call$options
    arguments$MYname <- MY_call$arguments$MYname
    arguments$MYoptions <- MY_call$options
    arguments$XHname <- XH_call$arguments$XHname
    arguments$HPop <- XH_options$H
    XH_options$H <- NULL
    arguments$XHoptions <- XH_options
  } else if (identical(entry$name, "xds_setup_mosy")) {
    L_call <- .get_xds_log_call(entry, "setup_L_obj")
    MY_call <- .get_xds_log_call(entry, "setup_MY_obj")
    XH_call <- .get_xds_log_call(entry, "setup_XH_obj")
    arguments$Lname <- L_call$arguments$Lname
    arguments$Loptions <- L_call$options
    arguments$MYname <- MY_call$arguments$MYname
    arguments$MYoptions <- MY_call$options
    arguments$HPop <- XH_call$options$H
  } else if (identical(entry$name, "xds_setup_aquatic")) {
    L_call <- .get_xds_log_call(entry, "setup_L_obj")
    MY_call <- .get_xds_log_call(entry, "setup_MY_obj")
    arguments$Lname <- L_call$arguments$Lname
    arguments$Loptions <- L_call$options
    arguments$MYoptions <- MY_call$options
  } else if (identical(entry$name, "xds_setup_human")) {
    MY_call <- .get_xds_log_call(entry, "setup_MY_obj")
    XH_call <- .get_xds_log_call(entry, "setup_XH_obj")
    XH_options <- XH_call$options
    arguments$XHname <- XH_call$arguments$XHname
    arguments$HPop <- XH_options$H
    XH_options$H <- NULL
    arguments$XHoptions <- XH_options
    arguments$MYoptions <- MY_call$options
  } else if (identical(entry$name, "xds_setup_eir")) {
    XH_call <- .get_xds_log_call(entry, "setup_XH_obj")
    XH_options <- XH_call$options
    arguments$XHname <- XH_call$arguments$XHname
    arguments$HPop <- XH_options$H
    XH_options$H <- NULL
    arguments$XHoptions <- XH_options
    arguments$nStrata <- NULL
  } else {
    stop("Unsupported constructor log entry '", entry$name, "'.", call.=FALSE)
  }

  arguments
}

.new_xds_template_from_object <- function(xds_obj) {
  make_xds_object_template(
    xds=unclass(xds_obj$xds),
    frame=unclass(xds_obj$frame),
    nPatches=xds_obj$nPatches,
    habitat_membership=get_habitat_membership(xds_obj),
    habitat_multiplicity=get_habitat_multiplicity(xds_obj),
    residence=xds_obj$residence
  )
}

.replay_xds_log_entry <- function(entry, xds_obj) {
  if (entry$name %in% c(
    "xds_setup", "xds_setup_mosy", "xds_setup_aquatic",
    "xds_setup_human", "xds_setup_eir"
  )) {
    return(do.call(
      get(entry$name, mode="function"),
      .constructor_arguments_from_log(entry)
    ))
  }

  if (entry$name %in% .xds_logged_operations) {
    arguments <- entry$arguments
    arguments$xds_obj <- xds_obj
    if ("options" %in% names(entry)) {
      arguments["options"] <- list(entry$options)
    }
    return(do.call(
      get(entry$name, envir=environment(.replay_xds_log_entry), mode="function"),
      arguments,
      quote=TRUE
    ))
  }

  stop("Unsupported setup log entry '", entry$name, "'.", call.=FALSE)
}

#' @title Recreate an **xds** model from its setup log
#'
#' @description
#' Rebuild an **xds** model by replaying the setup calls recorded in its `log`.
#' Constructor entries replay their nested component setup calls as part of the
#' constructor, while standalone component setup entries are replayed in order.
#'
#' Replay support covers `xds_setup*()`, component setup, static parameter
#' changes, and advanced port setup recorded in the log. Nested calls are
#' reproduced by their parent operation rather than replayed separately.
#' Changes made by other functions or direct field assignment are not replayed.
#' Random setup methods may produce different values because RNG state is not
#' yet recorded.
#'
#' @param xds_obj an **`xds`** model object with a setup log
#'
#' @return a newly constructed **`xds`** model object
#' @seealso [xds_identical_configuration]
#' @export
xds_setup_from_log <- function(xds_obj) {
  if (!inherits(xds_obj, "xds_obj")) {
    stop("`xds_obj` must be an xds model object.", call.=FALSE)
  }
  if (!is.list(xds_obj$log) || length(xds_obj$log) == 0L) {
    stop("`xds_obj` does not contain any setup log entries.", call.=FALSE)
  }

  replayed <- NULL
  for (index in seq_along(xds_obj$log)) {
    entry <- xds_obj$log[[index]]
    if (!is.list(entry) || !is.character(entry$name) || length(entry$name) != 1L) {
      stop("Invalid setup log entry at position ", index, ".", call.=FALSE)
    }
    if (is.null(replayed) && !entry$name %in% c(
      "xds_setup", "xds_setup_mosy", "xds_setup_aquatic",
      "xds_setup_human", "xds_setup_eir"
    )) {
      replayed <- .new_xds_template_from_object(xds_obj)
    }
    replayed <- .replay_xds_log_entry(entry, replayed)
  }

  replayed
}

.xds_configuration <- function(xds_obj) {
  omitted <- c(
    "log", ".log_context", "outputs", "analysis", "terms", "eggs_laid", "max_ix"
  )
  xds_obj[intersect(names(xds_obj), omitted)] <- NULL
  for (component in c("L_obj", "MY_obj", "XH_obj", "V_obj")) {
    for (index in seq_along(xds_obj[[component]])) {
      module <- xds_obj[[component]][[index]]
      omitted <- c("inits", "ix")
      if (component %in% c("L_obj", "MY_obj")) {
        ports <- if (component == "L_obj") {
          c("psi", "phi", "xi", "theta")
        } else {
          c("eip", "f", "q", "g", "mu", "nu", "sigma", "K_matrix")
        }
        omitted <- c(omitted, paste0(ports, "_t"), paste0("es_", ports))
        if (component == "MY_obj") omitted <- c(omitted, "Omega", "Upsilon")
      }
      module[intersect(names(module), omitted)] <- NULL
      xds_obj[[component]][[index]] <- module
    }
  }
  xds_obj
}

.identical_xds_configuration_values <- function(x, y) {
  seen <- list()
  visited <- function(a, b) {
    for (pair in seen) {
      if (identical(a, pair[[1]]) && identical(b, pair[[2]])) return(TRUE)
    }
    seen[[length(seen) + 1L]] <<- list(a, b)
    FALSE
  }
  binding_environment <- function(name, env) {
    while (!identical(env, emptyenv())) {
      if (exists(name, envir=env, inherits=FALSE)) {
        if (bindingIsActive(name, env)) {
          stop("Cannot compare active binding '", name, "'.", call.=FALSE)
        }
        return(env)
      }
      env <- parent.env(env)
    }
    NULL
  }
  compare <- function(a, b) {
    if (identical(a, b)) return(TRUE)
    if (typeof(a) != typeof(b)) return(FALSE)

    if (is.function(a)) {
      if (!identical(a, b, ignore.environment=TRUE)) return(FALSE)
      if (visited(a, b)) return(TRUE)
      for (name in codetools::findGlobals(a, merge=TRUE)) {
        env_a <- binding_environment(name, environment(a))
        env_b <- binding_environment(name, environment(b))
        found_a <- !is.null(env_a)
        found_b <- !is.null(env_b)
        if (found_a != found_b) return(FALSE)
        if (found_a && !compare(
          get(name, envir=env_a, inherits=FALSE),
          get(name, envir=env_b, inherits=FALSE)
        )) return(FALSE)
      }
      return(TRUE)
    }

    if (is.environment(a)) {
      if (isNamespace(a) || isNamespace(b) ||
          identical(a, globalenv()) || identical(b, globalenv()) ||
          identical(a, emptyenv()) || identical(b, emptyenv())) return(FALSE)
      if (visited(a, b)) return(TRUE)
      bindings <- sort(ls(a, all.names=TRUE))
      if (!identical(bindings, sort(ls(b, all.names=TRUE)))) return(FALSE)
      for (name in bindings) {
        if (bindingIsActive(name, a) || bindingIsActive(name, b)) {
          stop("Cannot compare active binding '", name, "'.", call.=FALSE)
        }
        if (!compare(get(name, a, inherits=FALSE),
                     get(name, b, inherits=FALSE))) return(FALSE)
      }
      return(compare(parent.env(a), parent.env(b)))
    }

    if (is.list(a) && !isS4(a)) {
      if (length(a) != length(b)) return(FALSE)
      indices <- seq_along(b)
      attributes_b <- attributes(b)
      # Named configuration fields need not have been inserted in the same order.
      if (length(a) > 0L && !is.null(names(a)) &&
          all(nzchar(names(a))) && !anyDuplicated(names(a))) {
        if (anyDuplicated(names(b)) || !setequal(names(a), names(b))) return(FALSE)
        indices <- match(names(a), names(b))
        attributes_b$names <- names(a)
      }
      if (!compare(attributes(a), attributes_b)) return(FALSE)
      for (index in seq_along(a)) {
        if (!compare(a[[index]], b[[indices[[index]]]])) return(FALSE)
      }
      return(TRUE)
    }
    FALSE
  }
  compare(x, y)
}

#' @title Compare **xds** model configurations
#'
#' @description
#' Compare the current structure, modules, parameters, and configured ports of
#' two **xds** model objects. The comparison uses the objects themselves, not
#' their logs, and does not replay setup calls or run the models.
#'
#' @details
#' Logs, outputs, analysis, computed terms, egg-laying caches, state indices,
#' and module initial conditions are excluded. Cached bionomic values
#' (`*_t`), net effect sizes (`es_*`), and the derived `Omega` and `Upsilon`
#' matrices are excluded for the core mosquito ports. Their stored port
#' configurations are still compared.
#'
#' All other fields, including model names and module classes, are compared
#' exactly, with no numerical tolerance. Named list field order is ignored.
#' Functions are compared by code and the values of referenced bindings in
#' their enclosing environments, including captured helper functions.
#' Unused local bindings are ignored. This is a structural comparison, not
#' a proof of mathematical equivalence; dynamically looked-up bindings cannot
#' be inferred from function code. Active bindings in captured environments
#' are not supported.
#'
#' @param xds_obj1 an **`xds`** model object
#' @param xds_obj2 an **`xds`** model object
#'
#' @return `TRUE` if the configurations match, otherwise `FALSE`
#' @seealso [xds_setup_from_log], [xds_solve]
#' @export
xds_identical_configuration <- function(xds_obj1, xds_obj2) {
  if (!inherits(xds_obj1, "xds_obj") || !inherits(xds_obj2, "xds_obj")) {
    stop("Both arguments must be xds model objects.", call.=FALSE)
  }
  .identical_xds_configuration_values(
    .xds_configuration(xds_obj1),
    .xds_configuration(xds_obj2)
  )
}
