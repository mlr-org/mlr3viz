plot_rpart_tree = function(model, theme = theme_minimal()) {
  frame = model$frame
  node = as.integer(rownames(frame))
  is_leaf = frame$var == "<leaf>"
  depth = floor(log2(node))
  max_depth = max(depth)
  n_leaves = sum(is_leaf)

  # leaves are spread evenly in depth-first order, inner nodes are centered above their children
  x = rep(NA_real_, length(node))
  x[is_leaf] = seq_len(n_leaves)
  for (i in order(depth, decreasing = TRUE)) {
    if (!is_leaf[i]) {
      x[i] = mean(x[match(node[i] * 2L + 0:1, node)])
    }
  }
  y = ifelse(is_leaf, -max_depth, -depth)
  nodes = data.table(node = node, x = x, y = y, leaf = is_leaf, var = frame$var, n = frame$n)

  # edges from each parent to its children, labeled with the split condition
  split_labels = labels(model, minlength = 0L, collapse = FALSE)
  child = node[-1L]
  parent = match(child %/% 2L, node)
  edge_label = ifelse(child %% 2L == 0L, split_labels[parent, 1L], split_labels[parent, 2L])
  # edge labels are placed half a level below the parent so that labels of long edges do not collide with other nodes,
  # and on the outer side of their edge so that the labels of two siblings do not collide with each other
  t = 0.5 / (y[parent] - y[-1L])
  edges = data.table(
    x = x[parent],
    y = y[parent],
    xend = x[-1L],
    yend = y[-1L],
    label_x = x[parent] + t * (x[-1L] - x[parent]),
    label_y = y[parent] - 0.5,
    label_hjust = ifelse(child %% 2L == 0L, 1, 0),
    label = format_split_label(edge_label)
  )

  # the leaf distributions are drawn into a band below the leaf labels
  band_top = -max_depth - 0.25
  band_height = 1.2
  band_bottom = band_top - band_height
  target = all.vars(model$terms)[1L]

  p = ggplot() +
    geom_segment(
      data = edges,
      mapping = aes(x = .data[["x"]], y = .data[["y"]], xend = .data[["xend"]], yend = .data[["yend"]]),
      color = "grey50"
    ) +
    geom_label(
      data = edges,
      mapping = aes(x = .data[["label_x"]], y = .data[["label_y"]], label = .data[["label"]],
        hjust = .data[["label_hjust"]]),
      size = 3
    ) +
    geom_label(
      data = nodes[!nodes$leaf],
      mapping = aes(x = .data[["x"]], y = .data[["y"]], label = .data[["var"]]),
      fill = "grey95",
      fontface = "bold"
    ) +
    geom_label(
      data = nodes[nodes$leaf],
      mapping = aes(x = .data[["x"]], y = .data[["y"]], label = paste0("n=", .data[["n"]])),
      size = 3.5
    )

  if (model$method == "class") {
    levels = attr(model, "ylevels")
    k = length(levels)
    counts = frame$yval2[is_leaf, 1L + seq_len(k), drop = FALSE]
    props = counts / rowSums(counts)
    ymax = band_top - band_height * (t(apply(props, 1L, cumsum)) - props)
    bars = data.table(
      x = rep(x[is_leaf], k),
      ymin = as.vector(ymax - band_height * props),
      ymax = as.vector(ymax),
      class = factor(rep(levels, each = n_leaves), levels = levels)
    )

    p = p +
      geom_rect(
        data = bars,
        mapping = aes(xmin = .data[["x"]] - 0.4, xmax = .data[["x"]] + 0.4, ymin = .data[["ymin"]],
          ymax = .data[["ymax"]], fill = .data[["class"]]),
        alpha = 0.8,
        color = "#000000",
        linewidth = 0.5
      ) +
      scale_fill_viridis_d(target, end = 0.8)
  } else {
    response = stats::model.response(model$model)
    range = range(response)
    scale_y = function(v) band_bottom + band_height * (v - range[1L]) / max(diff(range), .Machine$double.eps)
    breaks = pretty(range, n = 4L)
    breaks = breaks[breaks >= range[1L] & breaks <= range[2L]]
    boxes = data.table(x = x[model$where], y = scale_y(response))
    ticks = data.table(y = scale_y(breaks), label = format(breaks))

    p = p +
      geom_segment(
        data = ticks,
        mapping = aes(x = 0.55, xend = n_leaves + 0.45, y = .data[["y"]], yend = .data[["y"]]),
        color = "grey90"
      ) +
      geom_text(
        data = ticks,
        mapping = aes(x = 0.5, y = .data[["y"]], label = .data[["label"]]),
        hjust = 1,
        size = 3
      ) +
      geom_boxplot(
        data = boxes,
        mapping = aes(x = .data[["x"]], y = .data[["y"]], group = .data[["x"]]),
        width = 0.6,
        fill = viridis::viridis(1, begin = 0.5),
        alpha = 0.8,
        color = "#000000",
        linewidth = 0.5
      ) +
      annotate("text", x = 0, y = band_bottom + band_height / 2, label = target, angle = 90, vjust = 0)
  }

  p +
    scale_x_continuous(expand = expansion(add = 0.5)) +
    labs(x = NULL, y = NULL) +
    theme +
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      legend.position = "bottom"
    )
}

format_split_label = function(x) {
  x = sub("^(<|>=|<=|>)\\s*", "\\1 ", x)
  x = gsub(",", ", ", x, fixed = TRUE)
  map_chr(x, function(label) paste(strwrap(label, width = 25L), collapse = "\n"))
}
