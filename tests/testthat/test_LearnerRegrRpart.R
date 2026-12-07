skip_if_not_installed("mlr3")
skip_if_not_installed("rpart")

test_that("autoplot.LearnerRegrRpart", {
  learner = mlr3::lrn("regr.rpart", keep_model = TRUE)$train(mlr3::tsk("mtcars"))
  p = autoplot(learner, type = "tree")
  expect_true(is_ggplot(p))
  expect_doppelganger("learner_regr.rpart", p)

  expect_true(is_ggplot(autoplot(learner, type = "ggparty")))
})

test_that("autoplot.LearnerRegrRpart works with a single leaf", {
  learner = mlr3::lrn("regr.rpart", keep_model = TRUE, minsplit = 1000L)$train(mlr3::tsk("mtcars"))
  p = autoplot(learner, type = "tree")
  expect_true(is_ggplot(p))
  expect_silent(ggplot2::ggplot_build(p))
})
