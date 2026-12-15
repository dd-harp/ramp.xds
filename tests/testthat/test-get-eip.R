test_that("get_eip reads stored realized values for the selected species", {
  model <- list(MY_obj=list(
    list(eip=c(10, 12), eip_t=c(8, 9), eip_obj=list(eip=c(6, 7))),
    list(eip=c(14, 16))
  ))
  original <- model
  expect_identical(get_eip(model), c(10, 12))
  expect_identical(get_eip(model, s=2), c(14, 16))
  expect_identical(model, original)
  expect_null(get_eip(list(MY_obj=list(list()))))
  expect_equal(get_eip(xds_setup(MYoptions=list(eip=11))), 11)
})
