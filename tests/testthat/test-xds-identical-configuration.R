test_that("independent models and replayed logs have identical configurations", {
  constructors <- list(
    function() xds_setup(Lname="basicL"),
    xds_setup_mosy, xds_setup_aquatic, xds_setup_human, xds_setup_eir
  )
  for (constructor in constructors) {
    model <- constructor()
    original <- model
    expect_true(xds_identical_configuration(model, constructor()))
    expect_true(xds_identical_configuration(model, xds_setup_from_log(model)))
    expect_identical(model, original)
  }

  model <- xds_setup_eir(season_par=ramp.func::makepar_F_sin(phase=30))
  expect_true(xds_identical_configuration(model, xds_setup_from_log(model)))
  expect_false(xds_identical_configuration(
    model, xds_setup_eir(season_par=ramp.func::makepar_F_sin(phase=31))
  ))
})

test_that("solver outputs and computed terms are not configuration", {
  constructors <- list(
    function() xds_setup(Lname="basicL"),
    xds_setup_mosy, xds_setup_aquatic, xds_setup_human, xds_setup_eir,
    function() xds_setup(MYname="macdonald"),
    function() xds_setup(MYname="GeM"),
    function() xds_setup(xds="dts", Lname="basicL")
  )
  for (constructor in constructors) {
    model <- constructor()
    solved <- xds_solve(model, Tmax=2)
    expect_true(xds_identical_configuration(model, solved))
    expect_true(xds_identical_configuration(solved, model))
    solved$analysis <- list(test=42)
    expect_true(xds_identical_configuration(model, solved))
    solved <- change_XH_pars(solved, list(r=0.1))
    if (model$XHname == "SIS") {
      expect_false(xds_identical_configuration(model, solved))
    }
  }
})

test_that("initial-condition changes, including population size, are excluded", {
  model <- xds_setup(Lname="basicL")
  changed <- change_L_inits(model, list(L=50))
  changed <- change_MY_inits(changed, list(M=100, P=10, Y=1))
  changed <- change_XH_inits(changed, list(H=2000, I=20))
  changed <- change_H(3000, changed)
  expect_false(identical(get_inits(model), get_inits(changed)))
  expect_true(xds_identical_configuration(model, changed))
  expect_true(xds_identical_configuration(model, xds_solve(changed, Tmax=2)))

  model$V_obj[[1]]$inits <- list(V=1)
  changed$V_obj[[1]]$inits <- list(V=2)
  expect_true(xds_identical_configuration(model, changed))
})

test_that("configuration comparison detects actual changes independently of logs", {
  model <- xds_setup(Lname="basicL")
  changes <- list(
    change_MY_pars(model, list(f=0.4)),
    change_L_pars(model, list(psi=0.2)),
    change_XH_pars(model, list(r=0.1)),
    setup_time_away(0.1, model),
    setup_visitors(1, model),
    setup_exposure("nb", model, list(sz=2)),
    xds_setup(Lname="trivialL"),
    xds_setup(Lname="basicL", nPatches=2, residence=1:2, habitat_membership=1:2),
    setup_MY_obj("SI", model, s=2)
  )
  for (changed in changes) {
    changed$log <- model$log
    expect_false(xds_identical_configuration(model, changed))
    expect_false(xds_identical_configuration(changed, model))
  }
  expect_false(xds_identical_configuration(
    model, xds_setup(Lname="basicL", model_name="different")
  ))
  equivalent <- change_MY_pars(model, list(f=0.3))
  expect_true(xds_identical_configuration(model, equivalent))
  equivalent$log <- NULL
  expect_true(xds_identical_configuration(model, equivalent))
  equivalent$MY_obj[[1]]$f_obj$f <- 0.3 + 1e-12
  expect_false(xds_identical_configuration(model, equivalent))
})

test_that("callbacks compare code and referenced captured values", {
  callback <- function(rate, unused=NULL) {
    force(rate)
    function(t, V=list()) rate * t
  }
  configure <- function(F) change_F_season(F, xds_setup_eir())
  model <- configure(callback(0.2, unused=1))
  expect_true(xds_identical_configuration(model, configure(callback(0.2, 2))))
  expect_false(xds_identical_configuration(model, configure(callback(0.3))))
  expect_false(xds_identical_configuration(
    model, configure(function(t, V=list()) 0.2 + t)
  ))

  with_helper <- function(rate) {
    helper <- callback(rate)
    function(t, V=list()) helper(t, V)
  }
  expect_true(xds_identical_configuration(
    configure(with_helper(1)), configure(with_helper(1))
  ))
  expect_false(xds_identical_configuration(
    configure(with_helper(1)), configure(with_helper(2))
  ))
  recursive <- function(rate) {
    force(rate)
    helper <- function(t) if (t <= 0) rate else helper(t - 1)
    function(t, V=list()) helper(t)
  }
  expect_true(xds_identical_configuration(
    configure(recursive(1)), configure(recursive(1))
  ))
  expect_false(xds_identical_configuration(
    configure(recursive(1)), configure(recursive(2))
  ))
})

test_that("captured environments and recursive references compare without execution", {
  callback <- function(rate) {
    settings <- new.env(parent=baseenv())
    settings$rate <- rate
    settings$self <- settings
    function(t, V=list()) {
      stop("Must not execute callbacks during comparison")
      settings$rate
    }
  }
  configure <- function(F) change_F_season(F, xds_setup_eir())
  expect_true(xds_identical_configuration(
    configure(callback(1)), configure(callback(1))
  ))
  expect_false(xds_identical_configuration(
    configure(callback(1)), configure(callback(2))
  ))
})

test_that("named field order does not affect the configuration", {
  model <- xds_setup()
  reordered <- model[rev(names(model))]
  class(reordered) <- class(model)
  reordered$MY_obj[[1]] <- reordered$MY_obj[[1]][rev(names(reordered$MY_obj[[1]]))]
  class(reordered$MY_obj[[1]]) <- class(model$MY_obj[[1]])
  expect_true(xds_identical_configuration(model, reordered))
})

test_that("runtime caches are excluded but port configuration remains compared", {
  model <- xds_setup(Lname="basicL")
  changed <- model
  changed$MY_obj[[1]]$f_t <- 0.9
  changed$MY_obj[[1]]$es_f <- 0.5
  changed$MY_obj[[1]]$Omega <- matrix(99)
  changed$MY_obj[[1]]$Upsilon <- matrix(99)
  changed$MY_obj[[1]]$K_matrix_t <- matrix(99)
  changed$MY_obj[[1]]$es_K_matrix <- 0.5
  changed$L_obj[[1]]$psi_t <- 0.9
  changed$L_obj[[1]]$es_psi <- 0.5
  changed$max_ix <- 99
  changed$MY_obj[[1]]$ix <- list(M=99)
  expect_true(xds_identical_configuration(model, changed))
  changed$MY_obj[[1]]$f_obj$f <- 0.4
  expect_false(xds_identical_configuration(model, changed))

  changed <- model
  class(changed$MY_obj[[1]]$f_obj) <- "different"
  expect_false(xds_identical_configuration(model, changed))
  changed <- model
  changed$MY_obj[[1]]$K_matrix <- matrix(1)
  expect_false(xds_identical_configuration(model, changed))
})

test_that("captured defaults and active bindings are handled explicitly", {
  configure <- function(F) change_F_season(F, xds_setup_eir())
  callback <- function(rate) {
    force(rate)
    function(t=rate, V=list()) t
  }
  expect_true(xds_identical_configuration(
    configure(callback(1)), configure(callback(1))
  ))
  expect_false(xds_identical_configuration(
    configure(callback(1)), configure(callback(2))
  ))
  a <- new.env()
  b <- new.env()
  makeActiveBinding("rate", function() stop("Must not evaluate"), a)
  makeActiveBinding("rate", function() stop("Must not evaluate"), b)
  f <- function(t, V=list()) rate * t
  g <- f
  environment(f) <- a
  environment(g) <- b
  expect_error(
    xds_identical_configuration(configure(f), configure(g)),
    "Cannot compare active binding 'rate'", fixed=TRUE
  )
})

test_that("configuration comparison requires model objects", {
  expect_error(xds_identical_configuration(list(), xds_setup()), "Both arguments")
  expect_error(xds_identical_configuration(xds_setup(), NULL), "Both arguments")
})
