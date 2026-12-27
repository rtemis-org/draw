# Every setup_*Config() function reads a whole-number double as an integer for
# each integer-typed argument, and rejects a fractional double.

setup_integer_cases <- function() {
  ns <- asNamespace("rtemis.draw")
  setups <- grep("^setup_.*Config$", getNamespaceExports(ns), value = TRUE)
  cases <- list()
  for (name in setups) {
    fn <- get(name, envir = ns)
    first <- body(fn)[[2L]]
    expect_true(
      is.call(first) && identical(first[[1L]], as.name("clean_integer_args")),
      label = paste0(name, "() starts with clean_integer_args()")
    )
    cls <- eval(first[[2L]], ns)
    args <- intersect(names(formals(fn)), names(cls@properties))
    for (arg in args) {
      if (!is_integer_property(cls@properties[[arg]])) {
        next
      }
      default <- eval(formals(fn)[[arg]], ns)
      value <- if (is.integer(default) && length(default) == 1L) default else 5L
      cases[[length(cases) + 1L]] <- list(
        name = name,
        fn = fn,
        arg = arg,
        value = value
      )
    }
  }
  cases
}

test_that("setup functions read whole-number doubles as integers", {
  cases <- setup_integer_cases()
  expect_gt(length(cases), 20L)
  for (case in cases) {
    args <- stats::setNames(list(as.double(case[["value"]])), case[["arg"]])
    config <- do.call(case[["fn"]], args)
    expect_identical(
      S7::prop(config, case[["arg"]]),
      case[["value"]],
      label = paste0(case[["name"]], "(", case[["arg"]], ")")
    )
  }
})

test_that("setup functions reject fractional doubles for integer arguments", {
  for (case in setup_integer_cases()) {
    args <- stats::setNames(list(case[["value"]] + 0.5), case[["arg"]])
    expect_error(
      do.call(case[["fn"]], args),
      class = "rtemis_input_error",
      label = paste0(case[["name"]], "(", case[["arg"]], " = ", args[[1L]], ")")
    )
  }
})

test_that("draw_heatmap() takes a whole-number double row_cut", {
  x <- matrix(stats::rnorm(36), 6L, dimnames = list(letters[1:6], LETTERS[1:6]))
  cut <- function(k) draw_heatmap(x, cluster_rows = TRUE, row_cut = k)
  expect_s3_class(cut(2), "htmlwidget")
  expect_error(cut(2.5), class = "rtemis_input_error")
})
