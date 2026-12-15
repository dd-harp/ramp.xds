test_that("accumulation configuration replays without qualitative analysis", {
  model <- xds_setup()
  expect_s3_class(model$MY_obj[[1]]$accumulate_fqZ, "accumulate_fqZ_off")
  baseline <- xds_solve(model, Tmax=2)
  enabled <- set_fqZ_accumulation(model, TRUE)
  expect_s3_class(enabled$MY_obj[[1]]$accumulate_fqZ, "accumulate_fqZ_on")
  expect_identical(tail(enabled$log, 1)[[1]]$name, "set_fqZ_accumulation")
  expect_true(xds_identical_configuration(enabled, xds_setup_from_log(enabled)))
  solved <- xds_solve(enabled, Tmax=2)
  expect_length(solved$MY_obj[[1]]$ix$vc_ix, 1)
  for (variable in c("M", "P", "Y")) {
    expect_equal(solved$outputs$orbits$MY[[1]][[variable]],
                 baseline$outputs$orbits$MY[[1]][[variable]], tolerance=1e-5)
  }
  disabled <- set_fqZ_accumulation(enabled, FALSE)
  expect_identical(disabled$MY_obj, model$MY_obj)
  expect_true(xds_identical_configuration(disabled, xds_setup_from_log(disabled)))
})

test_that("accumulation configuration validates its arguments", {
  for (enabled in list(NA, 1, "yes", logical(), c(TRUE, FALSE))) {
    expect_error(set_fqZ_accumulation(xds_setup(), enabled), "single non-missing logical")
  }
  expect_error(set_fqZ_accumulation(xds_setup(), TRUE, s=0), "existing vector species")
  expect_error(set_fqZ_accumulation(xds_setup(MYname="GeM"), TRUE), "only the SI")
})
