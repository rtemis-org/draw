# test-category_labels.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

test_that("category_label_angle is 90 or 45 in every chart with a category axis", {
  x <- c("Cardiology", "Emergency medicine", "Oncology")
  y <- c(4, 9, 2)
  setups <- list(
    setup_BarConfig(x = "x", y = "y"),
    setup_LineConfig(x = "x", y = "y"),
    setup_BoxplotConfig(x = "y"),
    setup_HeatmapConfig()
  )
  for (config in setups) {
    expect_identical(config@category_label_angle, 90)
  }
  expect_identical(
    setup_BarConfig(x = "x", y = "y", category_label_angle = 45L) |>
      S7::prop("category_label_angle") |>
      as.numeric(),
    45
  )
  expect_error(
    draw_bar(x, y, category_label_angle = 30),
    "category_label_angle"
  )

  # The axis states the angle where it is not the default.
  angle <- function(...) {
    lapply(
      list(
        draw_bar(x, y, ...),
        draw_line(x, y, ...),
        draw_boxplot(split(y, x), ...),
        draw_violin(split(rep(y, 3L), rep(x, 3L)), ...),
        draw_heatmap(matrix(y, 1L, dimnames = list("a", x)), ...)
      ),
      function(widget) raw_option(widget)[["xAxis"]][["rtemisLabelAngle"]]
    )
  }
  expect_identical(angle(), vector("list", 5L))
  expect_equal(angle(category_label_angle = 45), as.list(rep(45, 5L)))
  expect_null(
    raw_option(draw_bar(x, y, horizontal = TRUE, category_label_angle = 45))[[
      "yAxis"
    ]][["rtemisLabelAngle"]]
  )
})
