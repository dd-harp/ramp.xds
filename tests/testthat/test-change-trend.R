test_that("trend changes use family updates and rebuild EIR forcing", {
  for(constructor in list(ramp.func::makepar_F_spline,
                          ramp.func::makepar_F_splineX,
                          ramp.func::makepar_F_spline2)){
    pars <- constructor(c(0, 100, 200, 365), c(-1, 2, .5, 1), c=.5)
    model <- xds_setup_eir(trend_par=pars)
    updated <- change_trend(list(c=2), model)
    expected <- ramp.func::change_function_par(list(c=2), pars)
    expect_identical(get_trend(updated), expected)
    expect_identical(get_trend(model), pars)
    expect_identical(get_trend(updated)$yy, pars$yy)
    expect_equal(updated$EIR_obj$F_trend(1:365),
                 ramp.func::make_function(expected)(1:365))
    entry <- tail(updated$log, 1)[[1]]
    expect_identical(entry$name, "change_trend")
    expect_identical(entry$arguments, list(X=list(c=2), s=1))
    expect_equal(length(updated$log), length(model$log)+1L)
    expect_true(xds_identical_configuration(updated, xds_setup_from_log(updated)))
    updated <- change_trend(list(yy=c(2, 3, 4, 1)), updated)
    expect_identical(get_trend(updated)$tt, pars$tt)
    expect_equal(get_trend(updated)$c, 2)
    expect_equal(get_trend(updated)$yy, c(2, 3, 4, 1))
  }
})

test_that("Lambda trend installation selects model components not spline nodes", {
  model <- xds_setup(Lname="basicL")
  model$forced_by <- structure("Lambda", class="Lambda")
  model$L_obj[[1]]$trend_par <- ramp.func::makepar_F_spline2(0:3, 1:4)
  model$L_obj[[2]] <- model$L_obj[[1]]
  updated <- change_trend(list(yy=-2, c=.5), model, s=2)
  expect_identical(updated$L_obj[[1]], model$L_obj[[1]])
  expect_equal(get_trend(updated, 2)$yy, rep(-2, 4))
  expect_equal(get_trend(updated, 2)$c, .5)
  expect_identical(get_trend(updated, 2)$tt, get_trend(model, 2)$tt)
  expect_equal(updated$L_obj[[2]]$F_trend(0:3), rep(2.25, 4))
})

test_that("invalid trend changes fail and unforced models retain behavior", {
  model <- xds_setup_eir(trend_par=ramp.func::makepar_F_spline2(0:3, 1:4))
  original <- model
  expect_error(change_trend(list(unknown=1), model), "named list")
  expect_error(change_trend(list(tt=0:3), model), "named list")
  expect_error(change_trend(list(yy=NA_real_), model), "Invalid spline update")
  expect_identical(model, original)
  unforced <- xds_setup()
  unforced$forced_by <- structure("none", class="none")
  updated <- change_trend(list(c=2), unforced)
  expect_null(get_trend(updated))
  expect_identical(updated[names(updated)!="log"], unforced[names(unforced)!="log"])
  expect_equal(length(updated$log), length(unforced$log)+1L)
})

test_that("legacy spline APIs can still replace nodes and preserve offsets", {
  model <- xds_setup_eir(trend_par=ramp.func::makepar_F_spline2(0:3, 1:4, c=.5))
  updated <- change_spline(list(tt=0:4, yy=rep(2, 5)), model)
  expect_equal(get_trend(updated)$tt, 0:4)
  expect_equal(get_trend(updated)$yy, rep(2, 5))
  expect_equal(get_trend(updated)$c, .5)
  expect_equal(updated$EIR_obj$F_trend(0:4), rep(6.25, 5))
  updated <- change_spline_y(rep(3, 5), updated)
  expect_equal(updated$EIR_obj$F_trend(0:4), rep(12.25, 5))
})

test_that("trend installation does not assume spline parameter names", {
  model <- xds_setup_eir(trend_par=ramp.func::makepar_F_c(1))
  testthat::local_mocked_bindings(
    change_function_par=function(X, F_obj, ix=NULL){
      ramp.func::makepar_F_c(X$value)
    }, .package="ramp.func")
  updated <- change_trend(list(value=3), model)
  expect_identical(get_trend(updated), ramp.func::makepar_F_c(3))
  expect_equal(updated$EIR_obj$F_trend(100), 3)
})
