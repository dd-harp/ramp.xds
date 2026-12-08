test_that("static changers and advanced port setup record arguments and replay", {
  model <- xds_setup(Lname="basicL")
  original <- model
  cases <- list(
    change_L_pars=list(options=list(psi=0.2)),
    change_MY_pars=list(options=list(f=0.4)),
    change_XH_pars=list(options=list(r=0.02)),
    change_psi=list(psi=0.2, s=1),
    change_phi=list(phi=0.1, s=1),
    change_xi=list(xi=0.1, s=1),
    change_theta=list(theta=0.02, s=1),
    change_K_matrix=list(K_matrix=matrix(0)),
    setup_K_matrix=list(name=matrix(0)),
    change_habitat_search_weights=list(search_weights=2),
    setup_habitat_search_weights=list(name=2),
    change_blood_search_weights=list(blood_search_weights=2),
    setup_blood_search_weights=list(name=2),
    change_bad_habitats=list(bad_habitats=2),
    setup_bad_habitats=list(name=2),
    change_ovitraps=list(ovitraps=2),
    setup_ovitraps=list(name=2),
    change_other_blood_hosts=list(other_blood_hosts=2),
    setup_other_blood_hosts=list(name=2),
    change_blood_traps=list(blood_traps=2),
    setup_blood_traps=list(name=2),
    change_births=list(birth_rates=1),
    setup_births=list(name=1),
    change_deaths=list(death_rates=0.01),
    setup_deaths=list(name=list(name="constant", death_rates=0.01)),
    change_time_away=list(time_away=0.1),
    setup_time_away=list(name=0.1),
    change_timespent_matrix=list(timespent=matrix(1)),
    setup_timespent=list(name=matrix(1)),
    change_travel_eir=list(travel_eir=0.2),
    setup_travel_eir=list(name=0.2),
    change_visitors=list(visitors=2),
    setup_visitors=list(name=2),
    change_vis_kappa=list(vis_kappa=0.1),
    setup_vis_kappa=list(name=0.1),
    setup_exposure=list(EHname="nb", options=list(sz=2)),
    setup_F_circadian=list(F_circadian="setup"),
    setup_mass_treatment=list(mda=F_one, msat=F_zero)
  )
  for (parameter in c("eip", "f", "g", "mu", "nu", "q", "sigma")) {
    cases[[paste0("change_", parameter)]] <- list()
    value <- if (parameter == "eip") 12 else 0.2
    cases[[paste0("setup_", parameter)]] <- list(name=value)
    cases[[paste0("setup_F_", parameter)]] <- list(name=value)
  }
  cases$setup_sigma <- list(name="as_is", options=list(sigma=0.2))
  cases$setup_F_sigma <- cases$setup_sigma

  for (name in names(cases)) {
    arguments <- c(list(xds_obj=model), cases[[name]])
    result <- do.call(get(name), arguments)
    expect_equal(length(result$log), length(model$log) + 1L, info=name)
    entry <- tail(result$log, 1)[[1]]
    expect_identical(entry$name, name)
    expect_s3_class(entry$time, "POSIXct")
    expect_false("xds_obj" %in% names(entry$arguments))
    for (argument in setdiff(names(cases[[name]]), "options")) {
      expect_identical(entry$arguments[[argument]], cases[[name]][[argument]])
    }
    if ("options" %in% names(cases[[name]])) {
      expect_identical(entry$options, cases[[name]]$options)
    }
    expect_null(result$.log_context)
    expect_equal(
      without_xds_log(xds_setup_from_log(result)),
      without_xds_log(result),
      info=name
    )
  }
  expect_identical(model, original)
})

test_that("nested operations and list redispatch do not become top-level entries", {
  model <- xds_setup()
  options <- list(name="constant", death_rates=0.01)
  result <- setup_deaths(options, model)
  entry <- tail(result$log, 1)[[1]]

  expect_length(result$log, 2)
  expect_identical(entry$name, "setup_deaths")
  expect_identical(entry$arguments$name, options)
  expect_identical(
    vapply(entry$calls, `[[`, character(1), "name"),
    c("change_deaths", "setup_births")
  )
  expect_identical(entry$calls[[2]]$calls[[1]]$name, "change_births")
  expect_null(result$.log_context)

  result <- setup_f(0.4, result)
  expect_length(result$log, 3)
  expect_identical(
    vapply(result$log[[3]]$calls, `[[`, character(1), "name"),
    c("setup_F_f", "change_f")
  )
  expect_equal(
    without_xds_log(xds_setup_from_log(result)),
    without_xds_log(result)
  )
})

test_that("forcing changes record functions and parameter objects", {
  model <- xds_setup_eir(
    season_par=ramp.func::makepar_F_sin(),
    trend_par=structure(list(tt=0:2, yy=c(1, 2, 1)), class="splinef")
  )
  constant <- structure(list(c=2), class="c")
  cases <- list(
    setup_season=list(X=constant),
    change_season=list(X=list(pw=2, bottom=0.1, phase=30)),
    change_mean_forcing=list(X=0.2),
    change_F_season=list(F=F_one),
    change_F_trend=list(F=F_one),
    change_F_shock=list(F=F_one),
    change_F_age=list(F=F_one),
    change_age=list(X=constant),
    change_shock=list(shock_par=constant),
    change_trend=list(X=list(tt=0:2, yy=c(2, 3, 2))),
    change_spline=list(X=list(tt=0:2, yy=c(2, 3, 2))),
    change_spline_y=list(yy=c(2, 3, 2))
  )
  for (name in names(cases)) {
    result <- do.call(get(name), c(list(xds_obj=model), cases[[name]]))
    entry <- tail(result$log, 1)[[1]]
    expect_length(result$log, 2)
    expect_identical(entry$name, name)
    for (argument in names(cases[[name]])) {
      expect_identical(entry$arguments[[argument]], cases[[name]][[argument]])
    }
    replayed <- xds_setup_from_log(result)
    expect_equal(replayed$EIR_obj$eir, result$EIR_obj$eir)
    for (field in c("F_season", "F_trend", "F_shock", "F_age")) {
      expect_equal(replayed$EIR_obj[[field]](1), result$EIR_obj[[field]](1))
    }
  }
})

test_that("logging retains species indices and evaluated options", {
  model <- xds_setup(Lname="basicL")
  model <- setup_MY_obj("SI", model, s=2)
  options <- list(f=0.4)
  model <- change_MY_pars(model, options, s=2)
  options$f <- 0.8
  model <- setup_time_away(0.2, model, i=1)

  expect_identical(model$log[[3]]$arguments$s, 2)
  expect_identical(model$log[[3]]$options, list(f=0.4))
  expect_identical(model$log[[4]]$arguments$i, 1)
  replayed <- xds_setup_from_log(model)
  expect_equal(replayed$MY_obj[[2]]$f_obj$f, 0.4)
  expect_equal(replayed$XH_obj[[1]]$time_away, 0.2)
  expect_equal(without_xds_log(replayed), without_xds_log(model))

  hosts <- list(nStrata=c(1, 2), XH_obj=list(list(), list()))
  hosts <- change_deaths(c(0.1, 0.2), hosts, i=2)
  expect_identical(hosts$log[[1]]$arguments$i, 2)
  expect_identical(hosts$XH_obj[[2]]$death_obj$death_rates, c(0.1, 0.2))
})

test_that("failed setup leaves the caller's log and context unchanged", {
  model <- xds_setup()
  original <- model
  expect_error(setup_f(-1, model), "f >= 0", fixed=TRUE)
  expect_identical(model, original)
  result <- setup_f(0.4, model)
  expect_length(result$log, 2)
  expect_null(result$.log_context)
})

test_that("aliases, random draws, and runtime evaluations preserve logging boundaries", {
  model <- xds_setup()
  result <- setup_blood_feeding_rates(0.4, model)
  expect_identical(tail(result$log, 1)[[1]]$name, "setup_f")

  set.seed(123)
  expected <- stats::rbeta(1, 280, 1000)
  seed <- .Random.seed
  set.seed(123)
  result <- setup_F_f("random", model)
  expect_identical(result$MY_obj[[1]]$f_obj$f, expected)
  expect_identical(.Random.seed, seed)
  expect_identical(tail(result$log, 1)[[1]]$arguments$name, "random")

  evaluated <- update_interfaces(result)
  solved <- xds_solve(evaluated, Tmax=2)
  expect_identical(evaluated$log, result$log)
  expect_identical(solved$log, result$log)
  expect_identical(change_MY_inits(model, list(M=100))$log, model$log)
})

test_that("logged generics retain S3 introspection and extension dispatch", {
  expect_identical(getS3method("setup_MY_obj", "SI"), setup_MY_obj.SI)
  expect_identical(getS3method("setup_F_f", "as_is"), setup_F_f.as_is)
  expect_identical(getS3method("change_MY_pars", "SI"), change_MY_pars.SI)

  setup_method <- function(XHname, xds_obj, options=list(), i=1) {
    xds_obj$V_obj[[i]] <- structure(options, class="logging_test")
    xds_obj
  }
  change_method <- function(xds_obj, options=list(), i=1) {
    xds_obj$V_obj[[i]]$rate <- options$rate
    xds_obj
  }
  ns <- asNamespace("ramp.xds")
  method_table <- get(".__S3MethodsTable__.", envir=ns)
  registerS3method("setup_V_obj", "logging_test", setup_method, envir=ns)
  registerS3method("change_V_pars", "logging_test", change_method, envir=ns)
  tryCatch({
    model <- setup_V_obj("logging_test", xds_setup(), list(rate=0.1))
    model <- change_V_pars(model, list(rate=0.2))
    expect_identical(model$log[[2]]$name, "setup_V_obj")
    expect_identical(model$log[[2]]$arguments$XHname, "logging_test")
    expect_identical(model$log[[3]]$name, "change_V_pars")
    expect_identical(model$V_obj[[1]]$rate, 0.2)
    expect_equal(
      without_xds_log(xds_setup_from_log(model)),
      without_xds_log(model)
    )
  }, finally=rm(
    list=c("setup_V_obj.logging_test", "change_V_pars.logging_test"),
    envir=method_table
  ))
})
