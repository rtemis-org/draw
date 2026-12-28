# fit_model.R
# Named fits: GLM, polynomial, loess, and GAM are fitted here, every other
# algorithm by rtemis.

# The first rtemis release exporting fit_predict().
RTEMIS_FIT_VERSION <- "1.4.1"

# The most rows of a loess fit with a band. The standard errors of loess take
# time and memory in proportion to the square of the rows.
MOST_LOESS_BAND_ROWS <- 10000L

#' Fit a named model and predict new data
#'
#' The single fitting step behind `fit =` in scatter, line, fit, and 3D
#' scatter drawings. `"glm"` uses [stats::glm()]; `"polynomial"` a GLM of a
#' raw polynomial of the features, of degree `degree`; `"loess"`
#' [stats::loess()] with span `span`; and `"gam"` [mgcv::gam()] with a cubic
#' regression spline of basis dimension `k` per feature, whose smoothness REML
#' selects. `FIT_ARGUMENTS` holds the defaults of these arguments. The names
#' match in any case. Any other name is an rtemis supervised learning algorithm,
#' trained by `rtemis::fit_predict()`.
#'
#' The interval is computed on the scale of the link and transformed to that of
#' the outcome, so the band of a binomial fit lies within 0 and 1. Its default
#' multiplier of the standard error gives a pointwise 95% confidence interval:
#' the quantile of the t distribution at the residual degrees of freedom where
#' the dispersion is estimated, as for a Gaussian fit and loess, and the normal
#' quantile otherwise, as for binomial and Poisson fits and rtemis learners.
#' A loess fit of more than `MOST_LOESS_BAND_ROWS` rows has no interval.
#'
#' `params` are passed to the learner: to [stats::glm()] for GLM and
#' polynomial, except `degree`; to [stats::loess()] for loess, `span`
#' included; to [mgcv::gam()] for GAM, except `k` and `bs`, which set the basis
#' dimension and the basis of every smooth term, and `engine`, which names the
#' GAM implementation and must be `"mgcv"`; and to the algorithm's
#' `rtemis::setup_*()` function otherwise.
#'
#' @param x data.frame: Features, one column per predictor.
#' @param y Numeric: Outcome, one value per row of `x`.
#' @param newdata data.frame: Features to predict, with the columns of `x`.
#' @param fit Character: Model name.
#' @param se Logical: Whether an interval is wanted.
#' @param params Optional Named list: Learner arguments.
#' @param se_times Optional Numeric `[0, Inf)`: Multiplier of the standard error.
#'   NULL takes that of the 95% confidence interval.
#'
#' @return Named list: `fitted` (Numeric predictions for `newdata`, on the
#'   response scale), `lower` and `upper` (Numeric interval bounds, or NULL when
#'   not wanted or unavailable), and `rsq` (Numeric training R-squared, NA for a
#'   constant outcome, NULL for a family other than the Gaussian, which has
#'   none).
#'
#' @author EDG
#' @keywords internal
#' @noRd
fit_model_values <- function(
  x,
  y,
  newdata,
  fit,
  se,
  params = NULL,
  se_times = NULL
) {
  method <- tolower(fit)
  if (!method %in% FIT_MODELS) {
    out <- rtemis_fit_predict(fit)(
      x,
      y,
      newdata,
      algorithm = fit,
      params = params,
      se = se,
      verbosity = 0L
    )
    # A learner without standard errors has no interval.
    bounds <- fit_bounds(
      out[["fitted"]],
      if (se) out[["se"]],
      se_times %||% stats::qnorm(0.975)
    )
    return(c(out["fitted"], bounds, out["rsq"]))
  }
  reserved <- intersect(names(params), c("formula", "data"))
  if (length(reserved) > 0L) {
    abort(
      "Remove ",
      paste0("`", reserved, "`", collapse = ", "),
      " from fit_params: draw supplies the model formula and data.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  engine <- if (method == "gam") fit_argument("gam", "engine", params)
  if (!is.null(engine) && engine != "mgcv") {
    abort(
      "fit_params engine = \"",
      engine,
      "\" is fitted by rtemislive; rtemis.draw fits gam with mgcv. ",
      "Remove engine from fit_params, or set it to \"mgcv\".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (method == "loess") {
    se <- se && has_loess_band(length(y))
    # Without an interval, the statistics that its standard errors need are left
    # out; the curve is the same.
    if (!se && !any(c("control", "statistics") %in% names(params))) {
      params[["statistics"]] <- "none"
    }
  }
  data <- x
  data[[".outcome"]] <- y
  terms <- names(x)
  learner <- switch(
    method,
    gam = "mgcv::gam",
    loess = "stats::loess",
    "stats::glm"
  )
  model <- tryCatch(
    switch(
      method,
      gam = {
        check_dependencies("mgcv")
        # `k` and `bs` belong to each smooth term, not to gam() itself.
        k <- fit_argument("gam", "k", params)
        check_distinct(x, k)
        smooth <- sprintf(
          "s(%s, bs = %s, k = %d)",
          terms,
          deparse(params[["bs"]] %||% "cr"),
          k
        )
        do.call(
          mgcv::gam,
          c(
            list(
              stats::reformulate(smooth, response = ".outcome"),
              data = data,
              method = params[["method"]] %||% "REML"
            ),
            params[setdiff(names(params), c("k", "bs", "engine", "method"))]
          )
        )
      },
      polynomial = {
        degree <- fit_argument("polynomial", "degree", params)
        # Powers of centered and scaled features: those of a large value, such as
        # a calendar year, are collinear in double precision. The fitted curve is
        # the same polynomial.
        for (term in terms) {
          center <- mean(data[[term]])
          scale <- stats::sd(data[[term]])
          if (!is.finite(scale) || scale == 0) {
            scale <- 1
          }
          data[[term]] <- (data[[term]] - center) / scale
          newdata[[term]] <- (newdata[[term]] - center) / scale
        }
        term <- paste0(
          "poly(",
          paste(terms, collapse = ", "),
          ", degree = ",
          degree,
          ", raw = TRUE)"
        )
        do.call(
          stats::glm,
          c(
            list(stats::reformulate(term, response = ".outcome"), data = data),
            params[setdiff(names(params), "degree")]
          )
        )
      },
      loess = {
        do.call(
          stats::loess,
          c(
            list(
              stats::reformulate(terms, response = ".outcome"),
              data = data,
              span = fit_argument("loess", "span", params)
            ),
            params[setdiff(names(params), "span")]
          )
        )
      },
      do.call(
        stats::glm,
        c(
          list(stats::reformulate(terms, response = ".outcome"), data = data),
          params
        )
      )
    ),
    error = function(e) {
      # What this package refuses keeps its own message.
      if (inherits(e, "rtemis_error")) {
        stop(e)
      }
      refuse_fit(
        learner,
        "() failed: ",
        sub("[.]$", "", conditionMessage(e)),
        ". Check fit_params against ?",
        learner,
        "."
      )
    }
  )
  pred <- if (method == "loess") {
    if (se) {
      stats::predict(model, newdata = newdata, se = TRUE)
    } else {
      list(fit = stats::predict(model, newdata = newdata))
    }
  } else {
    stats::predict(model, newdata = newdata, type = "link", se.fit = TRUE)
  }
  family <- if (method == "loess") stats::gaussian() else model[["family"]]
  residual <- if (method == "loess") {
    stats::residuals(model)
  } else {
    stats::residuals(model, type = "response")
  }
  # A fit without residual degrees of freedom has no interval at any multiplier.
  times <- if (se) se_quantile(model)
  if (!is.null(se_times) && !is.null(times) && !is.nan(times)) {
    times <- se_times
  }
  total <- sum((y - mean(y))^2)
  c(
    list(
      fitted = unname(as.numeric(family[["linkinv"]](pred[["fit"]])))
    ),
    fit_bounds(
      unname(as.numeric(pred[["fit"]])),
      if (se) unname(as.numeric(pred[["se.fit"]])),
      times,
      family
    ),
    list(
      rsq = if (family[["family"]] == "gaussian") {
        if (total > 0) 1 - sum(residual^2) / total else NA_real_
      }
    )
  )
} # /rtemis.draw::fit_model_values


# %% FIT_ARGUMENTS ----
# The arguments of `fit_params` that this package reads itself, by the name of
# the fit, with the type, the bounds, and the default of each. The options of
# `@rtemis/draw` (`FIT_OPTIONS`) are written from this list. The other members
# of `fit_params` go to the learner as they are.
FIT_ARGUMENTS <- list(
  glm = list(),
  polynomial = list(
    degree = prop_integer(
      3L,
      min = 1L,
      description = "Degree of the polynomial."
    )
  ),
  loess = list(
    span = prop_number(
      0.75,
      exclusive_min = 0,
      description = paste(
        "Share of the points in each local regression. Above 1, every point",
        "takes part, with weights that differ less."
      )
    )
  ),
  gam = list(
    k = prop_integer(
      10L,
      min = 3L,
      description = paste(
        "Basis dimension of each smooth term: the curve has at most k - 1",
        "degrees of freedom, and x needs at least k distinct values."
      )
    ),
    engine = prop_string(
      "mgcv",
      enum = c("mgcv", "pygam", "statsmodels"),
      description = paste(
        "Implementation of the additive model. rtemis.draw fits with mgcv."
      )
    )
  )
)


# %% FIT_MODELS ----
# The fit names rtemis.draw computes itself; any other is an rtemis learner.
FIT_MODELS <- names(FIT_ARGUMENTS)


# %% fit_argument ----
#' Read one argument of a fit
#'
#' The value of `fit_params`, or the default of the argument in
#' `FIT_ARGUMENTS` where `fit_params` does not hold it.
#'
#' @param fit Character: Name of the fit in `FIT_ARGUMENTS`.
#' @param name Character: Name of the argument.
#' @param params Optional Named list: `fit_params`.
#'
#' @return Integer, Numeric, or Character: The value, in the type of the
#'   argument.
#'
#' @author EDG
#' @keywords internal
#' @noRd
fit_argument <- function(fit, name, params) {
  argument <- FIT_ARGUMENTS[[fit]][[name]]
  value <- params[[name]]
  if (is.null(value)) {
    return(argument[["default"]])
  }
  if (is.integer(argument[["default"]])) {
    value <- clean_int(value)
  }
  problem <- argument[["validator"]](value)
  if (!is.null(problem)) {
    abort(
      "`",
      name,
      "` in `fit_params` ",
      problem[[1L]],
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  value
} # /rtemis.draw::fit_argument


# %% check_distinct ----
#' Stop where a feature has fewer distinct values than its smooth term needs
#'
#' @param x data.frame: Features, one column per predictor.
#' @param k Integer: Basis dimension of each smooth term.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_distinct <- function(x, k) {
  for (name in names(x)) {
    n <- length(unique(x[[name]]))
    if (n < k) {
      refuse_fit(
        "`",
        name,
        "` must have at least ",
        k,
        " distinct values for a GAM of basis dimension ",
        k,
        ", not ",
        n,
        ". Set `fit = \"glm\"`, or a smaller `k` in `fit_params`."
      )
    }
  }
  invisible()
} # /rtemis.draw::check_distinct


# %% refuse_fit ----
#' Stop a fit that the data cannot support
#'
#' The condition has the class `rtemis_fit_error`, by which `fit_curves()` keeps
#' the points of one group of several and names the reason in a message.
#'
#' @param ... Character: Parts of the message.
#'
#' @return Does not return.
#'
#' @author EDG
#' @keywords internal
#' @noRd
refuse_fit <- function(...) {
  abort(
    ...,
    class = c("rtemis_fit_error", "rtemis_value_error", "rtemis_input_error"),
    verbosity = 0L
  )
} # /rtemis.draw::refuse_fit


# %% se_quantile ----
#' Multiplier of the standard error for a pointwise 95% confidence interval
#'
#' A fit that passes through every point has no residual degrees of freedom.
#' Those of loess and of a GAM are sums that rounding leaves near 0, on either
#' side of it, so a fit has some only above `1.5e-8` per row. Those of loess are
#' the ratio of two such sums, which rounding can bring to any value, so each
#' sum is held to that bound.
#'
#' @param model Model of [stats::glm()], [mgcv::gam()], or [stats::loess()].
#'
#' @return Numeric: The 0.975 quantile of the t distribution at the residual
#'   degrees of freedom where the dispersion is estimated, which
#'   [stats::summary.glm()] decides in the same way, and of the normal
#'   distribution otherwise. `NaN` without residual degrees of freedom.
#'
#' @author EDG
#' @keywords internal
#' @noRd
se_quantile <- function(model) {
  if (inherits(model, "loess")) {
    sums <- c(model[["one.delta"]], model[["two.delta"]])
    df <- sums[[1L]]^2 / sums[[2L]]
  } else {
    family <- model[["family"]]
    dispersion <- family[["dispersion"]]
    is_estimated <- model[["scale.estimated"]] %||%
      !(isTRUE(is.finite(dispersion)) ||
        family[["family"]] %in% c("binomial", "poisson"))
    if (!is_estimated) {
      return(stats::qnorm(0.975))
    }
    sums <- df <- model[["df.residual"]]
  }
  least <- sqrt(.Machine[["double.eps"]]) * length(model[["residuals"]])
  if (isTRUE(min(sums) > least)) stats::qt(0.975, df) else NaN
} # /rtemis.draw::se_quantile


# %% fit_bounds ----
#' Bounds of a fit's interval on the scale of the outcome
#'
#' @param predictor Numeric: Predictions on the scale of the link.
#' @param se Optional Numeric: Their standard errors on that scale.
#' @param times Optional Numeric: Multiplier of the standard error.
#' @param family Optional family: Its inverse link transforms the bounds. NULL
#'   leaves them on the scale of `predictor`.
#'
#' @return Named list: `lower` and `upper`, both NULL without standard errors or
#'   without residual degrees of freedom to state them, where a bound is not
#'   finite, and where the interval crosses the pole of an inverse link, beyond
#'   which it has no upper bound.
#'
#' @author EDG
#' @keywords internal
#' @noRd
fit_bounds <- function(predictor, se, times, family = NULL) {
  none <- list(lower = NULL, upper = NULL)
  if (is.null(se) || is.null(times)) {
    return(none)
  }
  ends <- list(predictor - times * se, predictor + times * se)
  if (!is.null(family)) {
    if (family[["link"]] %in% c("inverse", "1/mu^2") && any(ends[[1L]] <= 0)) {
      return(none)
    }
    ends <- lapply(ends, family[["linkinv"]])
  }
  if (!all(is.finite(unlist(ends)))) {
    return(none)
  }
  # An inverse link can fall, which exchanges the ends.
  list(
    lower = as.numeric(pmin(ends[[1L]], ends[[2L]])),
    upper = as.numeric(pmax(ends[[1L]], ends[[2L]]))
  )
} # /rtemis.draw::fit_bounds


#' Find rtemis's fitting bridge
#'
#' rtemis is optional: only fits other than GLM and GAM need it.
#'
#' @param fit Character: Model name, for the error message.
#'
#' @return Function: `rtemis::fit_predict()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
rtemis_fit_predict <- function(fit) {
  if (!rtemis_fit_available()) {
    abort(
      "fit = \"",
      fit,
      "\" is fitted by rtemis (>= ",
      RTEMIS_FIT_VERSION,
      "): install or update rtemis, or use fit = \"glm\", \"polynomial\", \"loess\", or \"gam\".",
      class = c("rtemis_dependency_error", "rtemis_input_error")
    )
  }
  # Looked up at run time: a static rtemis::fit_predict reference fails
  # R CMD check against rtemis releases older than RTEMIS_FIT_VERSION.
  getExportedValue("rtemis", "fit_predict")
} # /rtemis.draw::rtemis_fit_predict


#' Whether an rtemis release with the fitting bridge is installed
#'
#' Checks for the export itself rather than the version number, so a
#' development build of rtemis that predates the bridge also reads as missing.
#'
#' @return Logical: TRUE when rtemis can be loaded and exports `fit_predict()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
rtemis_fit_available <- function() {
  requireNamespace("rtemis", quietly = TRUE) &&
    "fit_predict" %in% getNamespaceExports("rtemis")
} # /rtemis.draw::rtemis_fit_available


# %% fit_curves ----
#' Fit the curves a chart config asks for
#'
#' One curve per `y` column and group level, or per `y` column over every group
#' when `fit_per_group` is `FALSE`, each evaluated at `n_fit` points over the
#' range of its x values, with its interval when `se` is set and the model has
#' standard errors. The rows fitted are those with a finite x and y, a group
#' when the config binds one, and `keep`.
#'
#' One group or `y` column of several whose rows support no fit keeps its points
#' without a curve, and a message names it and the reason. The call stops where
#' none has a fit.
#'
#' @param config [ScatterConfig] or [LineConfig] with `fit` set.
#' @param data data.frame: The rows the chart draws.
#' @param keep Optional Logical: Rows the chart draws, one per row of `data`.
#'
#' @return List of curves, each a named list: `y`, `group` (NULL without a
#'   group and for a pooled fit), `x`, `fitted`, `lower`, `upper` (NULL
#'   without an interval), and `rsq`; NULL when `fit` is unset.
#'
#' @author EDG
#' @keywords internal
#' @noRd
fit_curves <- function(config, data, keep = NULL) {
  if (is.null(config@fit)) {
    return(NULL)
  }
  x <- data[[config@x]]
  if (!is.numeric(x)) {
    abort(
      "A fit needs a numeric x; column '",
      config@x,
      "' is not numeric.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  group <- if (!is.null(config@group)) data[[config@group]]
  keep <- keep %||% rep(TRUE, nrow(data))
  if (!is.null(group)) {
    keep <- keep & !is.na(group)
  }
  per_group <- !is.null(group) && config@fit_per_group
  groups <- if (per_group) group_keys(group, keep)
  levels <- if (per_group) groups[["levels"]] else list(NULL)
  curves <- list()
  refused <- list()
  bandless <- character()
  # The names of a curve among several, empty for the one curve of a chart.
  curve_names <- function(y_name, level) {
    paste(
      c(
        if (length(config@y) > 1L) paste0("'", y_name, "'"),
        if (per_group) paste0("group '", chart_text(level), "'")
      ),
      collapse = ", "
    )
  }
  for (y_name in config@y) {
    y <- data[[y_name]]
    for (level in levels) {
      rows <- keep & is.finite(x) & is.finite(y)
      if (!is.null(level)) {
        rows <- rows & groups[["key"]] == level
      }
      curve <- tryCatch(
        fit_curve(x[rows], y[rows], config),
        rtemis_fit_error = identity
      )
      if (inherits(curve, "error")) {
        refused[[length(refused) + 1L]] <- list(
          y = y_name,
          group = level,
          error = curve
        )
        next
      }
      curves[[length(curves) + 1L]] <- c(
        list(y = y_name, group = level),
        curve
      )
      n <- sum(rows)
      if (config@se && tolower(config@fit) == "loess" && !has_loess_band(n)) {
        of <- curve_names(y_name, level)
        counted <- paste(format(n, big.mark = ","), "rows")
        bandless <- c(
          bandless,
          if (nzchar(of)) paste0(of, " (", counted, ")") else counted
        )
      }
    }
  }
  if (length(refused) && !length(curves)) {
    stop(refused[[1L]][["error"]])
  }
  for (one in refused) {
    msg(
      "Drew",
      curve_names(one[["y"]], one[["group"]]),
      "without a fit:",
      conditionMessage(one[["error"]])
    )
  }
  if (length(bandless)) {
    msg(
      "Drew the loess curve without a band for",
      paste0(paste(bandless, collapse = "; "), "."),
      "The band takes at most",
      format(MOST_LOESS_BAND_ROWS, big.mark = ","),
      "rows in one fit; for a band at this size, use `fit = \"gam\"`."
    )
  }
  curves
} # /rtemis.draw::fit_curves


# %% has_loess_band ----
#' Whether a loess fit of `n` rows has a band
#'
#' @param n Integer: Number of rows fitted.
#'
#' @return Logical.
#'
#' @author EDG
#' @keywords internal
#' @noRd
has_loess_band <- function(n) {
  n <= MOST_LOESS_BAND_ROWS
} # /rtemis.draw::has_loess_band


# %% fit_curve ----
#' Fit one curve
#'
#' @param x,y Numeric: The finite pairs fitted.
#' @param config [ScatterConfig] or [LineConfig]: The fit members.
#'
#' @return Named list: `x`, `fitted`, `lower`, `upper`, `rsq`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
fit_curve <- function(x, y, config) {
  n <- length(x)
  distinct <- length(unique(x))
  if (n < 3L || distinct < 2L) {
    refuse_fit(
      "A fit must have at least 3 rows with a finite x and y, and two distinct x values, not ",
      n,
      ngettext(n, " row", " rows"),
      " and ",
      distinct,
      ngettext(distinct, " distinct x value.", " distinct x values."),
      " Add observations, or unset `fit`."
    )
  }
  newdata <- data.frame(x = seq(min(x), max(x), length.out = config@n_fit))
  pred <- fit_model_values(
    data.frame(x = x),
    y,
    newdata,
    config@fit,
    config@se,
    config@fit_params,
    config@se_times
  )
  c(list(x = newdata[["x"]]), pred)
} # /rtemis.draw::fit_curve
