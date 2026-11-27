test_that("point_shape uses numeric codes on estimate and summary rows", {
  raw <- structured_rows()
  raw$marker <- c(NA, NA, 15L, NA, NA, 18L)

  plot <- make_structured_plot(raw, point_shape = "marker", point_size = "n")
  built <- ggplot2::ggplot_build(plot)
  points <- Filter(function(layer) "shape" %in% names(layer), built$data)[[1L]]
  sizes <- built$plot$scales$get_scales("size")

  expect_equal(points$shape, c(15, 18))
  expect_equal(points$size, sizes$map(c(55, 115)))
  expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")

  for (invalid_shape in c(NA, 15.5, 26)) {
    raw$marker[3L] <- invalid_shape
    expect_error(
      make_structured_plot(raw, point_shape = "marker"),
      "shape codes",
      class = "ggforestplotR_invalid_plot"
    )
  }
})

test_that("categorical shapes preserve grouped estimate and interval alignment", {
  raw <- data.frame(
    term = rep(c("Age", "Treatment"), c(3, 2)),
    model = factor(c("B", "A", NA, "B", "A"), levels = c("B", "A")),
    estimate = c(0.1, 0.2, 0.3, 0.4, 0.5),
    conf.low = c(0.1, 0.2, 0.3, 0.4, 0.5) - 0.05,
    conf.high = c(0.1, 0.2, 0.3, 0.4, 0.5) + 0.05,
    marker = factor(c("Pooled", "Trial", "Pooled", "Trial", "Pooled"))
  )

  shapes <- c(Trial = 15L, Pooled = 18L)
  plot <- ggforestplot(raw, group = "model", point_shape = "marker") +
    ggplot2::scale_shape_manual(values = shapes)
  built <- ggplot2::ggplot_build(plot)
  points <- Filter(function(layer) "shape" %in% names(layer), built$data)[[1L]]
  intervals <- Filter(function(layer) "ymin" %in% names(layer), built$data)[[1L]]
  marker_labels <- raw$marker[match(points$x, raw$estimate)]

  expect_equal(points$shape, unname(shapes[as.character(marker_labels)]))
  expect_equal(
    as.numeric(points$y),
    as.numeric(intervals$y[match(points$x, intervals$x)])
  )

  composed <- add_split_table(plot, left_columns = "term")
  forest <- attr(composed, "ggforestplotR_composition")$forest_plot
  composed_points <- Filter(
    function(layer) "shape" %in% names(layer), ggplot2::ggplot_build(forest)$data
  )[[1L]]
  expect_equal(composed_points[c("x", "y", "shape")], points[c("x", "y", "shape")])
})

test_that("point_shape still accepts fixed numeric and named shapes", {
  raw <- structured_rows()

  for (shape in list(17, "square")) {
    plot <- make_structured_plot(raw, point_shape = shape)
    built <- ggplot2::ggplot_build(plot)
    points <- Filter(function(layer) "shape" %in% names(layer), built$data)[[1L]]
    expect_equal(points$shape, rep(shape, 2))
    expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")
  }
})
