test_that("full and mosquito frames pass emergence results to egg laying", {
  for (frame in c("full", "mosy")) {
    env <- new.env(parent = asNamespace("ramp.xds"))
    name <- paste0("xds_compute_terms.", frame)
    compute <- copy_package_function(name, env)
    for (step in c("Forcing", "Health", "VectorControl1", "Resources",
                   "Importation", "BloodFeeding", "AquaticHabitats",
                   "MosquitoBionomics", "VectorControl2",
                   "VectorControlEffectSizes", "Transmission", "Exposure")) {
      env[[step]] <- function(t, y = NULL, xds_obj) {
        if (missing(xds_obj)) y else xds_obj
      }
    }
    env$Emergence <- function(t, y, xds_obj) {
      expect_identical(t, 2)
      expect_identical(y, c(3, 4))
      xds_obj$steps <- c(xds_obj$steps, "emergence")
      xds_obj
    }
    env$EggLaying <- function(t, y, xds_obj) {
      expect_identical(t, 2)
      expect_identical(y, c(3, 4))
      expect_identical(xds_obj$steps, "emergence")
      xds_obj$steps <- c(xds_obj$steps, "egg_laying")
      xds_obj
    }
    result <- compute(2, c(3, 4), list(steps = character()))
    expect_identical(result$steps, c("emergence", "egg_laying"))
  }
})
