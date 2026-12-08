test_that("component setup calls are nested under xds_setup", {
  model <- xds_setup(
    Lname="basicL",
    Loptions=list(psi=0.2),
    MYname="SI",
    MYoptions=list(f=0.3),
    XHname="SIS",
    XHoptions=list(r=0.02),
    nPatches=2,
    residence=c(1, 2),
    habitat_membership=c(1, 2)
  )

  expect_length(model$log, 1)
  entry <- model$log[[1]]
  expect_identical(entry$name, "xds_setup")
  expect_equal(entry$arguments, list(
    xds="xde",
    nPatches=2,
    residence=c(1, 2),
    habitat_membership=c(1, 2),
    habitat_multiplicity=1,
    searchB=list(),
    TSoptions=list(),
    searchQ=list(),
    Koptions=list(),
    model_name="unnamed"
  ))
  expect_identical(
    vapply(entry$calls, `[[`, character(1), "name"),
    c(
      "setup_L_obj", "setup_MY_obj", "setup_XH_obj",
      "setup_K_matrix", "setup_habitat_search_weights",
      "setup_blood_search_weights", "setup_timespent"
    )
  )
  expect_equal(entry$calls[[1]]$options, list(psi=0.2))
  expect_equal(entry$calls[[2]]$options, list(f=0.3))
  expect_equal(entry$calls[[3]]$options, list(r=0.02, H=1000))
  expect_null(model$.log_context)

  replayed <- xds_setup_from_log(model)
  expect_identical(without_xds_log(replayed), without_xds_log(model))
})

test_that("other xds_setup functions each have one parent log entry", {
  models <- list(
    xds_setup_mosy(),
    xds_setup_aquatic(),
    xds_setup_human(),
    xds_setup_eir()
  )
  names <- c(
    "xds_setup_mosy",
    "xds_setup_aquatic",
    "xds_setup_human",
    "xds_setup_eir"
  )

  for (index in seq_along(models)) {
    expect_length(models[[index]]$log, 1)
    expect_identical(models[[index]]$log[[1]]$name, names[[index]])
    expect_true(length(models[[index]]$log[[1]]$calls) > 0)
    expect_null(models[[index]]$.log_context)
    expect_identical(
      without_xds_log(xds_setup_from_log(models[[index]])),
      without_xds_log(models[[index]])
    )
  }
})

test_that("standalone component setup calls append readable log entries", {
  model <- make_xds_object_template(nPatches=2, habitat_membership=1:2, residence=1:2)
  options <- list(f=0.4)

  model <- setup_MY_obj("SI", model, options=options, s=1)

  expect_length(model$log, 1)
  expect_identical(model$log[[1]]$name, "setup_MY_obj")
  expect_equal(model$log[[1]]$arguments, list(MYname="SI", s=1))
  expect_equal(model$log[[1]]$options, options)
  expect_true(length(model$log[[1]]$calls) > 0)

  replayed <- xds_setup_from_log(model)
  expect_identical(without_xds_log(replayed), without_xds_log(model))
})

test_that("setup replay applies standalone calls after the constructor", {
  model <- setup_MY_obj(
    "SI",
    xds_setup(),
    options=list(f=0.4),
    s=2
  )

  expect_length(model$log, 2)
  expect_identical(model$log[[2]]$name, "setup_MY_obj")
  expect_identical(
    without_xds_log(xds_setup_from_log(model)),
    without_xds_log(model)
  )
})

test_that("constructor replay preserves non-default setup arguments", {
  dispersal <- matrix(c(-1, 1, 1, -1), 2)
  model <- xds_setup(
    nPatches=2,
    habitat_membership=1:2,
    residence=1:2,
    searchQ=c(1, 2),
    searchB=c(1, 2),
    Koptions=dispersal,
    model_name="replay-check"
  )

  expect_equal(model$log[[1]]$arguments$searchQ, c(1, 2))
  expect_equal(model$log[[1]]$arguments$searchB, c(1, 2))
  expect_equal(model$log[[1]]$arguments$Koptions, dispersal)
  expect_equal(
    without_xds_log(xds_setup_from_log(model)),
    without_xds_log(model)
  )
})

test_that("setup replay rejects an empty log", {
  expect_error(
    xds_setup_from_log(make_xds_object_template()),
    "does not contain any setup log entries"
  )
  expect_error(
    xds_setup_from_log("not an xds object"),
    "must be an"
  )
})

test_that("habitat structure and multiplicity changes are logged and replayed", {
  for (constructor in list(xds_setup, xds_setup_mosy)) {
    model <- constructor(
      nPatches=2,
      habitat_membership=c(1, 1, 2),
      habitat_multiplicity=c(2, 3, 4)
    )
    entry <- model$log[[1]]
    expect_identical(entry$arguments$habitat_membership, c(1, 1, 2))
    expect_identical(entry$arguments$habitat_multiplicity, c(2, 3, 4))
    expect_false("membership" %in% names(entry$arguments))
    expect_identical(entry$calls[[1]]$arguments, list(Lname=model$Lname, s=1))
    expect_true(xds_identical_configuration(model, xds_setup_from_log(model)))

    original <- model
    model <- change_habitat_multiplicity(c(5, 6, 7), model)
    expect_identical(model$log[[2]]$name, "change_habitat_multiplicity")
    expect_identical(
      model$log[[2]]$arguments,
      list(habitat_multiplicity=c(5, 6, 7))
    )
    expect_true(xds_identical_configuration(model, xds_setup_from_log(model)))
    expect_false(xds_identical_configuration(model, original))
    expect_null(model$.log_context)
  }

  model <- make_xds_object_template(
    nPatches=2, habitat_membership=c(1, 1, 2), habitat_multiplicity=c(2, 3, 4)
  )
  model <- setup_L_obj("basicL", model)
  expect_true(xds_identical_configuration(model, xds_setup_from_log(model)))
})
