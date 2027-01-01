test_that("renamed datasets no longer mask the modelling functions", {
  env <- new.env(parent = emptyenv())
  utils::data(list = c("agri_ordinal_data", "agri_composition_data",
                       "agri_censored_data"),
              package = "agriGLMflow", envir = env)
  expect_true(is.data.frame(env$agri_ordinal_data))
  expect_true(is.data.frame(env$agri_composition_data))
  expect_true(is.data.frame(env$agri_censored_data))
  expect_identical(dim(env$agri_ordinal_data), c(96L, 4L))
  expect_identical(dim(env$agri_composition_data), c(120L, 5L))
  expect_identical(dim(env$agri_censored_data), c(120L, 5L))
  # The exported names remain the modelling functions, not datasets.
  expect_true(is.function(agri_ordinal))
  expect_true(is.function(agri_composition))
  expect_true(is.function(agri_censored))
  # agri_example_data() uses the new names only.
  expect_identical(agri_example_data("agri_ordinal_data"),
                   env$agri_ordinal_data)
  expect_identical(agri_example_data("agri_composition_data"),
                   env$agri_composition_data)
  expect_identical(agri_example_data("agri_censored_data"),
                   env$agri_censored_data)
  expect_error(agri_example_data("agri_ordinal"))
  expect_error(agri_example_data("agri_composition"))
  expect_error(agri_example_data("agri_censored"))
})
