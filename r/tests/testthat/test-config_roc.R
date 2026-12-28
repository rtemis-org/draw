test_that("ROC configs validate settings and preserve portable bindings", {
  cfg <- setup_ROCConfig(
    fpr = "fp",
    tpr = "tp",
    digits = 2,
    legend_position = "top-right"
  )
  expect_s7_class(cfg, ROCConfig)
  expect_identical(cfg@type, "roc")
  expect_identical(cfg@digits, 2L)
  expect_identical(cfg@origin[["fpr"]], "user")
  expect_identical(cfg@origin[["legend_position"]], "user")
  expect_identical(setup_ROCConfig()@legend_position, "top-right")
  expect_false("auc" %in% names(to_list(cfg)))
  expect_identical(resolve(cfg), cfg)
  for (args in list(
    list(variant = "folds"),
    list(digits = 1.5),
    list(digits = -1),
    list(digits = 9),
    list(line_width = 0),
    list(line_width = Inf),
    list(fold_opacity = 2),
    list(square = NA),
    list(legend_position = "outside"),
    list(legend_position = NA_character_),
    list(palette = character()),
    list(fpr = "")
  )) {
    expect_error(do.call(setup_ROCConfig, args))
  }
  data <- data.frame(fp = c(0, 0, 1), tp = c(0, 1, 1))
  for (complete in c(FALSE, TRUE)) {
    path <- tempfile(fileext = ".json")
    on.exit(unlink(path), add = TRUE)
    write_chart_config(cfg, path, complete = complete)
    back <- read_chart_config(path)
    expect_identical(
      raw_option(compile(back, data)),
      raw_option(compile(cfg, data))
    )
  }
  schema <- chart_schema(
    ROCConfig,
    id = "https://example.org/roc.json",
    title = "ROC",
    description = "ROC records."
  )
  p <- schema[["properties"]]
  expect_identical(p[["type"]][["const"]], "roc")
  expect_identical(
    as.character(p[["variant"]][["enum"]]),
    c("aggregate", "per_resample")
  )
  expect_equal(p[["digits"]][["maximum"]], 8)
  expect_equal(p[["fold_opacity"]][["minimum"]], 0)
  expect_identical(
    as.character(p[["legend_position"]][["enum"]]),
    LEGEND_POSITIONS
  )
  expect_false(any(vapply(p, function(x) "default" %in% names(x), logical(1))))
  expect_identical(draw(cfg, data = data)[["x"]][["aspect"]][["ratio"]], 1)
  expect_identical(
    draw(cfg, data = data)[["x"]][["legendPosition"]],
    "top-right"
  )
  expect_null(draw(
    setup_ROCConfig(square = FALSE),
    data = data.frame(fpr = c(0, 1), tpr = c(0, 1))
  )[["x"]][["aspect"]])
})

test_that("factor splits and classes give the order of the curves", {
  splits <- c("Training", "Validation", "Test")
  keys <- expand.grid(class = c("b", "a"), split = rev(splits))
  keys[] <- lapply(keys, as.character)
  at <- rep(seq_len(nrow(keys)), each = 3L)
  data <- data.frame(
    keys[at, ],
    fpr = c(0, 0.2, 1),
    tpr = c(0, 0.8, 1),
    recall = c(0, 0.5, 1),
    precision = c(1, 0.8, 0.5)
  )
  curves <- function(setup, data) {
    drawn <- draw(setup(split = "split", class_label = "class"), data = data)
    groups <- jsonlite::fromJSON(drawn[["x"]][["build"]][["data"]])[["groups"]]
    paste(groups[["split"]], groups[["class"]])
  }
  for (setup in list(setup_ROCConfig, setup_PRConfig)) {
    expect_identical(
      curves(setup, data),
      paste(rep(rev(splits), each = 2L), c("b", "a"))
    )
    ordered <- transform(data, split = factor(split, splits))
    expect_identical(
      curves(setup, ordered),
      paste(rep(splits, each = 2L), c("b", "a"))
    )
    ordered[["class"]] <- factor(ordered[["class"]])
    expect_identical(
      curves(setup, ordered),
      paste(rep(splits, each = 2L), c("a", "b"))
    )
  }
})
