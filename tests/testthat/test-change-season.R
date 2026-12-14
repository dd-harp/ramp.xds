test_that("season changes use family updates and rebuild EIR forcing", {
  pars <- ramp.func::makepar_F_sin(phase=100, bottom=2)
  model <- xds_setup_eir(season_par=pars)
  updated <- change_season(list(phase=150), model)
  expected <- ramp.func::change_function_par(list(phase=150), pars)
  expect_identical(get_season(updated), expected)
  expect_identical(get_season(model), pars)
  expect_equal(updated$EIR_obj$F_season(1:365),
               ramp.func::make_function(expected)(1:365))
  entry <- tail(updated$log, 1)[[1]]
  expect_identical(entry$name, "change_season")
  expect_identical(entry$arguments, list(X=list(phase=150), ix=1))
  expect_equal(length(updated$log), length(model$log)+1L)
  expect_true(xds_identical_configuration(updated, xds_setup_from_log(updated)))
})

test_that("Lambda installation selects model components not parameter elements", {
  model <- xds_setup(Lname="basicL")
  model$forced_by <- structure("Lambda", class="Lambda")
  model$L_obj[[1]]$season_par <- ramp.func::makepar_F_sin(phase=10, bottom=2, N=5)
  model$L_obj[[2]] <- model$L_obj[[1]]
  updated <- change_season(list(phase=150), model, ix=2)
  expect_identical(updated$L_obj[[1]], model$L_obj[[1]])
  expect_equal(get_season(updated, 2)$phase, rep(150, 5))
  expect_identical(get_season(updated, 2)$bottom, get_season(model, 2)$bottom)
  expect_equal(updated$L_obj[[2]]$F_season(100),
               ramp.func::make_function(get_season(updated, 2))(100))
})

test_that("invalid family changes fail and unforced models retain their behavior", {
  model <- xds_setup_eir(season_par=ramp.func::makepar_F_sin())
  original <- model
  expect_error(change_season(list(unknown=1), model), "named list")
  expect_error(change_season(list(period=400), model), "named list")
  expect_identical(model, original)
  unforced <- xds_setup()
  unforced$forced_by <- structure("none", class="none")
  updated <- change_season(list(phase=150), unforced)
  expect_identical(updated[names(updated)!="log"], unforced[names(unforced)!="log"])
  expect_equal(length(updated$log), length(unforced$log)+1L)
})

test_that("model installation does not assume sin parameter names", {
  model <- xds_setup_eir(season_par=ramp.func::makepar_F_c(1))
  testthat::local_mocked_bindings(
    change_function_par=function(X, F_obj, ix=NULL){
      ramp.func::makepar_F_c(X$value)
    }, .package="ramp.func")
  updated <- change_season(list(value=3), model)
  expect_identical(get_season(updated), ramp.func::makepar_F_c(3))
  expect_equal(updated$EIR_obj$F_season(100), 3)
})
