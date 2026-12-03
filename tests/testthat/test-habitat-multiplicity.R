test_that("habitat multiplicity checker accepts only valid replicate counts", {
  expect_no_error(check_habitat_multiplicity(3, 1))
  expect_error(check_habitat_multiplicity(3, 2))
  expect_no_error(check_habitat_multiplicity(c(2L, 3L), 2))
  for (invalid in list(numeric(), 0, -1, 1.5, NA_real_, NaN, Inf,
                       .Machine$integer.max + 1, "2", TRUE, c(1, 2, 3))) {
    expect_error(check_habitat_multiplicity(invalid, 2))
  }
})

test_that("changing multiplicity refreshes habitat interfaces for all species", {
  model <- xds_setup(
    nPatches=2, habitat_membership=c(1, 1, 2)
  )
  model <- setup_L_obj("trivialL", model, s=2)
  model$patches$bad_habitats[[2]] <- model$patches$bad_habitats[[1]]
  model$patches$ovitraps[[2]] <- model$patches$ovitraps[[1]]
  model$nVectorSpecies <- 2
  model <- change_habitat_search_weights(c(1, 2, 3), model, s=2)
  original <- model
  changed <- change_habitat_multiplicity(c(2, 3, 4), model)

  expect_identical(model, original)
  expect_identical(get_habitat_multiplicity(changed), c(2, 3, 4))
  expect_identical(get_habitat_membership(changed), get_habitat_membership(model))
  expect_identical(changed$nHabitats, model$nHabitats)
  for (s in 1:2) {
    weights <- changed$L_obj[[s]]$search_weights
    expected_Q <- F_available_habitat(
      get_habitat_matrix(changed), weights, c(2, 3, 4)
    )
    expect_equal(changed$terms$Q[[s]], expected_Q)
    expect_equal(changed$terms$Qall[[s]], expected_Q)
    expect_equal(changed$habitats$laying_matrix[[s]],
                 make_U_matrix(weights, get_habitat_matrix(changed), expected_Q))
  }
  uniform <- change_habitat_multiplicity(rep(2L, 3), model)
  expect_identical(get_habitat_multiplicity(uniform), rep(2L, 3))
  expect_error(change_habitat_multiplicity(2, model))
  expect_error(change_habitat_multiplicity(c(1, 2), model))
  expect_error(change_habitat_multiplicity(0, model))
})

test_that("habitat membership and multiplicity are configured and validated", {
  expect_equal(
    F_available_habitat(diag(2), c(1, 2)),
    c(1, 2)
  )

  default <- xds_setup()
  expect_identical(get_habitat_membership(default), 1L)
  expect_identical(get_habitat_multiplicity(default), 1L)

  expanded_scalar <- xds_setup(
    nPatches=2, habitat_membership=c(1, 2), habitat_multiplicity=3
  )
  expect_identical(get_habitat_multiplicity(expanded_scalar), c(3L, 3L))
  template <- make_xds_object_template(
    nPatches=2, habitat_membership=c(1, 2)
  )
  model_with_L <- setup_L_obj("basicL", template)
  expect_length(model_with_L$L_obj[[1]]$search_weights, 2)

  for (invalid in list(0, -1, 1.5, NA_real_, Inf, "2", c(1, 2, 3))) {
    expect_error(
      xds_setup(habitat_membership=c(1, 2), habitat_multiplicity=invalid)
    )
  }
  expect_error(xds_setup(habitat_membership=c(0, 1)),
               "habitat_membership > 0")
})

test_that("multiplicity preserves per-copy egg input and aggregates availability and emergence", {
  compressed <- xds_setup(
    Lname="trivialL", nPatches=2,
    habitat_membership=c(1, 2), habitat_multiplicity=c(3, 1)
  )
  expanded <- xds_setup(
    Lname="trivialL", nPatches=2,
    habitat_membership=c(1, 1, 1, 2)
  )

  for (model_name in c("compressed", "expanded")) {
    model <- get(model_name)
    model$patches$bad_habitats[[1]] <- c(1, 2)
    model$patches$ovitraps[[1]] <- c(2, 1)
    model <- update_all_available_water(model)
    model <- update_U_matrix(model)
    assign(model_name, model)
  }

  expect_equal(compressed$terms$Q[[1]], c(3, 1))
  expect_equal(compressed$terms$Qall[[1]], c(6, 4))
  expect_equal(expanded$terms$Q[[1]], compressed$terms$Q[[1]])
  expect_equal(expanded$terms$Qall[[1]], compressed$terms$Qall[[1]])

  eggs_by_patch <- c(60, 40)
  compressed_zeta <- compressed$terms$Q[[1]] / compressed$terms$Qall[[1]]
  expanded_zeta <- expanded$terms$Q[[1]] / expanded$terms$Qall[[1]]
  compressed_eta <- F_eta(
    eggs_by_patch * compressed_zeta, compressed$habitats$laying_matrix[[1]]
  )
  expanded_eta <- F_eta(
    eggs_by_patch * expanded_zeta, expanded$habitats$laying_matrix[[1]]
  )
  expect_equal(compressed_eta[c(1, 1, 1, 2)], expanded_eta)
  expect_equal(compressed_eta, c(10, 10))

  compressed <- Emergence(0, numeric(), compressed)
  expanded <- Emergence(0, numeric(), expanded)
  expect_equal(as.vector(compressed$terms$Lambda[[1]]), c(300, 100))
  expect_equal(as.vector(compressed$terms$Lambda[[1]]),
               as.vector(expanded$terms$Lambda[[1]]))
  expect_equal(compressed$terms$alpha[[1]][1], expanded$terms$alpha[[1]][1])
  expect_equal(compressed$terms$alpha[[1]][2], expanded$terms$alpha[[1]][4])
})
