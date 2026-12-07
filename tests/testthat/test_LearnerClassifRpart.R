skip_if_not_installed("mlr3")
skip_if_not_installed("rpart")

test_that("autoplot.LearnerClassifRpart", {
  learner = mlr3::lrn("classif.rpart", keep_model = TRUE)$train(mlr3::tsk("iris"))
  p = autoplot(learner, type = "tree")
  expect_true(is_ggplot(p))
  expect_doppelganger("learner_classif.rpart", p)

  expect_true(is_ggplot(autoplot(learner, type = "ggparty")))
})

test_that("autoplot.LearnerClassifRpart works with a single leaf", {
  learner = mlr3::lrn("classif.rpart", keep_model = TRUE, minsplit = 1000L)$train(mlr3::tsk("iris"))
  p = autoplot(learner, type = "tree")
  expect_true(is_ggplot(p))
  expect_silent(ggplot2::ggplot_build(p))
})
