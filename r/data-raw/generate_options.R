# generate_options.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Writes the options of @rtemis/draw from the config classes and the themes:
#
#   defaults.ts  one constant per chart, the default of every config member,
#                `null` where the class leaves it unset, and one per theme, the
#                tokens of `theme_light()` and `theme_dark()`. The builders and
#                the themes of the package read it.
#   charts.ts    each member as its JSON Schema fragment with a `default` that
#                refers to defaults.ts, for a host that builds controls.
#   fits.ts      each argument of `fit_params` that the fits read, by the name
#                of the fit, as its fragment and its default.
#   theme.ts     each token of a theme as its fragment.
#
# The declaration of a class holds the name, the type, the allowed values, the
# bounds, the default, and the description of each member. Published schemas
# carry no default (`R/schema.R`); the options describe an interface.
#
# Run with `just ts-options`, which formats the files.

suppressMessages(pkgload::load_all(quiet = TRUE))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("Name the directory to write the options to.", call. = FALSE)
}

# The diagram widget draws Mermaid text, without a builder of @rtemis/draw.
charts <- chart_registry()
charts <- charts[sort(setdiff(names(charts), "mermaid"))]
# What identifies a document or tells where its values came from.
NOT_OPTIONS <- c("type", "dat_path", PROVENANCE_PROPS)

header <- "// Written by r/data-raw/generate_options.R from the config classes: run `just ts-options`."

to_json <- function(x) {
  as.character(jsonlite::toJSON(
    x,
    auto_unbox = TRUE,
    na = "null",
    null = "null",
    digits = I(16)
  ))
}

# `x-rtemis` holds the R type of a property and the marks of a column.
without_r_type <- function(fragment) {
  if (!is.list(fragment)) {
    return(fragment)
  }
  fragment[["x-rtemis"]] <- NULL
  lapply(fragment, without_r_type)
}

constant <- function(type) paste0(toupper(type), "_DEFAULTS")
# The TypeScript type of a class: `PrChartConfig` of `PRConfig`.
config_type <- function(cls) {
  name <- sub("Config$", "ChartConfig", cls@name)
  sub("^PRC", "PrC", sub("^ROCC", "RocC", name))
}

defaults <- character()
options <- character()
for (type in names(charts)) {
  cls <- charts[[type]][["cls"]]
  members <- config_members(cls())
  fragments <- chart_schema(cls, id = type, title = type, description = type)[[
    "properties"
  ]]
  values <- vapply(
    names(members),
    function(name) {
      value <- members[[name]]
      # A member that takes an array has an array as its default.
      if ("array" %in% fragments[[name]][["type"]] && !anyNA(value)) {
        value <- I(value)
      }
      paste0("  ", name, ": ", to_json(value), ",")
    },
    character(1L)
  )
  defaults <- c(
    defaults,
    paste0("/** The default of each member of `chart/", type, "/v1`. */"),
    paste0(
      "export const ",
      constant(type),
      " = /* @__PURE__ */ Object.freeze({"
    ),
    values,
    paste0("} as const satisfies Defaults<", config_type(cls), ">);"),
    ""
  )
  options <- c(
    options,
    paste0("  ", type, ": {"),
    vapply(
      setdiff(names(members), NOT_OPTIONS),
      function(name) {
        fragment <- without_r_type(fragments[[name]])
        # `NULL` where the member names no column.
        fragment[["x-rtemis"]] <- prop_declaration(cls@properties[[name]])[[
          "extensions"
        ]][["rtemis.draw"]]
        paste0(
          "    ",
          name,
          ": ",
          sub("}$", "", to_json(fragment)),
          ", default: ",
          constant(type),
          ".",
          name,
          " },"
        )
      },
      character(1L)
    ),
    "  },"
  )
}

# %% The two themes ----
# The font of a session is a setting of its user.
options(rtemis.font_family = NULL)

# A literal of TypeScript whose arrays and objects are frozen.
frozen <- function(x) {
  if (is.null(x)) {
    return("null")
  }
  if (is.list(x)) {
    entries <- paste0(names(x), ": ", vapply(x, frozen, character(1L)))
    return(paste0("Object.freeze({ ", paste(entries, collapse = ", "), " })"))
  }
  if (length(x) > 1L) {
    return(paste0("Object.freeze(", to_json(x), ")"))
  }
  to_json(x)
}

themes <- list(light = theme_light(), dark = theme_dark())
for (scheme in names(themes)) {
  theme <- themes[[scheme]]
  tokens <- lapply(stats::setNames(nm = THEME_TOKENS), function(name) {
    value <- prop(theme, name)
    if (!S7_inherits(value, A3Theme)) {
      return(value)
    }
    lapply(
      stats::setNames(nm = names(A3Theme@properties)),
      prop,
      object = value
    )
  })
  defaults <- c(
    defaults,
    paste0("/** The tokens that `theme_", scheme, "()` sets. */"),
    paste0(
      "export const ",
      toupper(scheme),
      "_THEME_DEFAULTS = /* @__PURE__ */ Object.freeze({"
    ),
    paste0(
      "  ",
      names(tokens),
      ": ",
      vapply(tokens, frozen, character(1L)),
      ","
    ),
    "} as const satisfies Defaults<ThemeInput>);",
    ""
  )
}

config_types <- vapply(
  charts,
  function(chart) config_type(chart[["cls"]]),
  character(1L)
)
writeLines(
  c(
    header,
    paste0(
      "import type { ",
      paste(config_types, collapse = ", "),
      " } from \"../index.ts\";"
    ),
    "import type { ThemeDocument } from \"../theme/tokens.ts\";",
    "import type { Defaults } from \"./types.ts\";",
    "",
    "/** What an author sets of a theme document. */",
    "type ThemeInput = Omit<ThemeDocument, \"origin\" | \"writer\">;",
    "",
    defaults,
    "/** The defaults of every chart, by its `type`. */",
    "export const CHART_DEFAULTS = /* @__PURE__ */ Object.freeze({",
    paste0("  ", names(charts), ": ", constant(names(charts)), ","),
    "});"
  ),
  file.path(args[[1L]], "defaults.ts")
)
writeLines(
  c(
    header,
    paste0(
      "import { ",
      paste(constant(names(charts)), collapse = ", "),
      " } from \"./defaults.ts\";"
    ),
    "import type { ChartOptions } from \"./types.ts\";",
    "",
    "/** The options of every chart, by its `type` and by the name of the member. */",
    "export const CHART_OPTIONS: ChartOptions = {",
    options,
    "};"
  ),
  file.path(args[[1L]], "charts.ts")
)
fits <- lapply(FIT_ARGUMENTS, function(arguments) {
  vapply(
    names(arguments),
    function(name) {
      fragment <- without_r_type(prop_to_JSONSchema(
        arguments[[name]],
        chart_schema_defs(),
        name = name
      ))
      fragment[["default"]] <- arguments[[name]][["default"]]
      paste0(name, ": ", to_json(fragment))
    },
    character(1L)
  )
})
writeLines(
  c(
    header,
    "import type { FitOptions } from \"./types.ts\";",
    "",
    "/** The arguments of `fit_params` by the `fit` that takes them, with their defaults. */",
    "export const FIT_OPTIONS: FitOptions = {",
    paste0(
      "  ",
      names(fits),
      ": { ",
      vapply(fits, paste, character(1L), collapse = ", "),
      " },"
    ),
    "};"
  ),
  file.path(args[[1L]], "fits.ts")
)
tokens <- theme_schema("theme")[["properties"]]
tokens <- without_r_type(tokens[setdiff(THEME_TOKENS, "scheme")])
writeLines(
  c(
    header,
    "import type { OptionFragment, ThemeToken } from \"./types.ts\";",
    "",
    "/** What each token of a theme takes. */",
    "export const THEME_TOKENS: Readonly<Record<ThemeToken, OptionFragment>> = {",
    paste0(
      "  ",
      names(tokens),
      ": ",
      vapply(tokens, to_json, character(1L)),
      ","
    ),
    "};"
  ),
  file.path(args[[1L]], "theme.ts")
)
cat(sprintf(
  "%d chart(s), %d option(s), %d theme token(s)\n",
  length(charts),
  sum(grepl(", default: ", options, fixed = TRUE)),
  length(tokens)
))
