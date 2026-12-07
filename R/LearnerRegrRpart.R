#' @export
#' @rdname autoplot.LearnerClassifRpart
#nolint next
autoplot.LearnerRegrRpart = function(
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
plot.LearnerRegrRpart = function(x, ...) {
  print(autoplot(x, ...))
}
