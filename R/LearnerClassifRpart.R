#' @title Plots for Rpart Learners
#'
#' @description
#' Visualizations for [mlr3::LearnerClassifRpart].
#' The argument `type` controls what kind of plot is drawn.
#' Possible choices are:
#'
#' * `"prediction"` (default): Decision boundary of the learner and the true class labels.
#' * `"tree"`: Visualizes the tree structure.
#'   Inner nodes show the split variable and edges show the split condition.
#'   Leaves show the number of observations and the class distribution (classification)
#'   or a boxplot of the target (regression).
#'   The deprecated value `"ggparty"` is an alias for `"tree"`.
#'
#' @param object ([mlr3::LearnerClassifRpart] | [mlr3::LearnerRegrRpart]).
#'
#' @template param_type
#' @template param_task
#' @template param_grid_points
#' @template param_expand_range
#' @template param_theme
#' @param ... (ignored).
#'
#' @return [ggplot2::ggplot()].
#'
#' @export
#' @examples
#' # classification
#' task = tsk("iris")
#' learner = lrn("classif.rpart", keep_model = TRUE)
#' learner$train(task)
#' autoplot(learner, type = "tree")
#'
#' # regression
#' task = tsk("mtcars")
#' learner = lrn("regr.rpart", keep_model = TRUE)
#' learner$train(task)
#' autoplot(learner, type = "tree")
#nolint next
autoplot.LearnerClassifRpart = function(
  object,
  type = "prediction",
  task = NULL,
  grid_points = 100L,
  expand_range = 0,
  theme = theme_minimal(),
  ...
) {
  assert_choice(type, choices = c("prediction", "tree", "ggparty"), null.ok = FALSE)
  assert_has_model(object)

  switch(
    type,
    "prediction" = {
      NextMethod()
    },

    "tree" = ,
    "ggparty" = {
      plot_rpart_tree(object$model, theme = theme)
    },

    stopf("Unknown plot type '%s'", type)
  )
}

#' @export
plot.LearnerClassifRpart = function(x, ...) {
  print(autoplot(x, ...))
}
