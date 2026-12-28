# schema.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# JSON Schema generation for the chart config classes.
#
# Each property's fragment comes from its `prop_*` declaration through
# `rtemis.core::prop_to_JSONSchema()`. This file assembles the fragments into
# the chart and theme documents, whose presence rules differ from those of
# `rtemis.core::class_to_JSONSchema()`, and adds the class rules of
# `config_validator()` as `allOf`.
#
# Two rules it enforces:
#
# 1. **No `default` is ever emitted.** A default is what an interface chooses
#    to fill in, not a fact about the document, and interfaces differ: a chart
#    pane in an IDE and a large web canvas fill in different values.
#    Round-trip fidelity comes from writing *resolved*
#    documents, not from sharing defaults.
# 2. **An input config requires nothing** beyond the discriminator, which
#    carries the document's shape. A config is partial by nature: the author
#    sets a subset and the interface fills in the rest. The `complete` variant
#    requires every property, which is a claim about a *written* document
#    rather than a constraint on what an author has to type.
#
# Each leaf is self-contained: it declares its own `type` constant and closes
# with `additionalProperties: false`, so it validates standalone rather than
# only through the dispatcher.

# %% JSON_SCHEMA_DIALECT ----
# The dialect every emitted document declares.
JSON_SCHEMA_DIALECT <- "https://json-schema.org/draft/2020-12/schema"


# %% schema_members ----
#' JSON Schema fragments of a class's properties
#'
#' Emits each property from its `prop_*` declaration.
#'
#' @param cls S7 class.
#' @param names Character: The properties to emit.
#' @param defs Environment: The document's collector, from
#'   `chart_schema_defs()`.
#'
#' @return Named list of JSON Schema fragments.
#'
#' @author EDG
#' @keywords internal
#' @noRd
schema_members <- function(cls, names, defs = chart_schema_defs()) {
  lapply(stats::setNames(nm = names), function(nm) {
    property <- cls@properties[[nm]]
    if (is.null(prop_spec(property))) {
      # A property with no declaration has no wire form and no way to describe
      # one. Failing here beats emitting a schema that quietly omits it.
      abort(
        "Property `",
        nm,
        "` of ",
        cls@name,
        " was not built by a prop_* factory, so it has no schema. Declare it ",
        "with one, or exclude it from the published class.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
    prop_to_JSONSchema(property, defs, name = nm)
  })
} # /rtemis.draw::schema_members


# %% chart_schema_defs ----
#' Start the emission of one schema document
#'
#' A `Theme` is referred to by the URL of the published theme record, and
#' `annotate_member()` marks the constants and the columns.
#'
#' @return Environment: The document's collector.
#'
#' @author EDG
#' @keywords internal
#' @noRd
chart_schema_defs <- function() {
  new_JSONSchema_defs(
    refs = c(`rtemis.draw::Theme` = paste0(THEME_SCHEMA_BASE, "record.json")),
    annotate = annotate_member
  )
} # /rtemis.draw::chart_schema_defs


# %% annotate_member ----
#' Mark the constants and the columns of a class
#'
#' A consumer that builds a form from the published contract reads
#' `role = "constant"` to leave the field out, and the marks of
#' `column_property()` to offer the columns of a table.
#'
#' @param fragment Named list: JSON Schema fragment.
#' @param declaration Named list: The declaration, as
#'   [rtemis.core::prop_declaration()] returns it.
#' @param site Named list: Where the fragment stands.
#'
#' @return `fragment`, annotated when it is a member with a `const` or a column.
#'
#' @author EDG
#' @keywords internal
#' @noRd
annotate_member <- function(fragment, declaration, site) {
  if (!identical(site[["kind"]], "member")) {
    return(fragment)
  }
  if (!is.null(fragment[["const"]])) {
    fragment[["x-rtemis"]] <- list(type = fragment[["type"]], role = "constant")
  }
  marks <- declaration[["extensions"]][["rtemis.draw"]]
  if (!is.null(marks)) {
    fragment[["x-rtemis"]] <- c(fragment[["x-rtemis"]], marks)
  }
  fragment
} # /rtemis.draw::annotate_member


# %% origin_property ----
#' JSON Schema fragment for a document's `origin` map
#'
#' A closed object with one entry per settable property. Records require every
#' entry; input documents may retain a nonempty partial provenance map. A record
#' missing an entry, or any map naming an unknown property, fails validation.
#'
#' Matches the `origin` block every `record.json` in the rtemis registry
#' carries. The chart vocabulary is the three of `ORIGIN_VALUES` a chart
#' produces: `"tuned"` needs a tuner and `"unset"` means a run never reached
#' the value, neither of which a chart has.
#'
#' @param names Character: The settable property names.
#' @param nullable Logical: Whether the map itself may be null, which it may be
#'   on an input config and may not be on a record.
#'
#' @return Named list: JSON Schema fragment.
#'
#' @author EDG
#' @keywords internal
#' @noRd
origin_property <- function(names, nullable) {
  entries <- lapply(names, function(nm) {
    list(type = "string", enum = I(ORIGIN_VALUES))
  })
  names(entries) <- names
  drop_nulls(list(
    type = if (nullable) c("object", "null") else "object",
    description = paste(
      "Where each value came from: 'user' if the author set it, 'default' if",
      "the interface filled it in, 'derived' if it was computed from the data.",
      "Carried through a re-write, never recomputed: a value the author chose",
      "must stay honored, while a defaulted one may be re-resolved for a",
      "different display."
    ),
    # Written by the interface, never authored: the map records what happened
    # to the *other* properties, so there is nothing here for a user to fill
    # in. It stays in the input schema because a re-write must be allowed to
    # carry it back in, which is exactly rtemis's `role = "state"` -- accepted
    # on input, not settable -- and is read as such by consumers building a
    # form from the published contract.
    readOnly = TRUE,
    `x-rtemis` = list(type = "object", role = "state"),
    properties = entries,
    required = if (!nullable) I(names) else NULL,
    minProperties = 1L,
    additionalProperties = FALSE
  ))
} # /rtemis.draw::origin_property


# %% writer_property ----
#' JSON Schema fragment for a document's `writer`
#'
#' Closed for the same reason as `origin`: the two keys are the whole contract,
#' so a third one is a mistake worth catching rather than a field to ignore.
#'
#' @param nullable Logical: Whether the block itself may be null.
#'
#' @return Named list: JSON Schema fragment.
#'
#' @author EDG
#' @keywords internal
#' @noRd
writer_property <- function(nullable) {
  list(
    type = if (nullable) c("object", "null") else "object",
    description = paste(
      "Which interface wrote this document, as `name` and `version`.",
      "Absent on an authored config."
    ),
    # Not settable, for the same reason as `origin`: the writer stamps this,
    # and "absent on an authored config" is the whole point.
    readOnly = TRUE,
    `x-rtemis` = list(type = "object", role = "state"),
    properties = list(
      name = list(
        type = "string",
        minLength = 1L,
        description = "The interface that wrote the document."
      ),
      version = list(
        type = "string",
        minLength = 1L,
        description = "Its version."
      )
    ),
    required = I(c("name", "version")),
    additionalProperties = FALSE
  )
} # /rtemis.draw::writer_property


# %% chart_schema ----
#' Generate a JSON Schema for a chart config class
#'
#' Emits the schema for one [ChartConfig] subclass: every property it declares
#' or inherits, typed from its `PropertySpec`, plus a constant for the `type`
#' discriminator. The result is self-contained -- it validates a chart document
#' on its own, without the family dispatcher.
#'
#' @details
#' Two kinds, differing only in what they require:
#'
#' - `complete = FALSE` (an **input config**) requires only `type`. The author
#'   sets a subset and the interface fills in the rest.
#' - `complete = TRUE` (an **output config**) requires every property, so a
#'   document that claims to be complete can be checked rather than trusted. The
#'   chart's own properties may still be null -- "this chart has no title" is a
#'   fact worth recording -- but the provenance maps may not: a document that
#'   cannot say where its values came from is not complete, whatever it claims.
#'
#' Neither emits a `default`: what an interface fills in is not a fact about
#' the document. Shared structural class rules are emitted in `allOf`, including
#' inherited rules. Input schemas allow omitted values to be resolved by an
#' interface; record schemas require every value. Numeric ordering, bound-column
#' contents, and statistical/data-dependent checks still run during construction
#' or compilation and cannot be inferred from JSON Schema validation alone.
#'
#' @param cls S7 class: A [ChartConfig] subclass.
#' @param id Character: The schema's `$id` URL.
#' @param title Character: Human-readable schema title.
#' @param description Character: What this chart is.
#' @param complete Logical: If TRUE, emit the output-config kind, requiring
#'   every property.
#'
#' @return Named list: The JSON Schema, ready for [jsonlite::toJSON()].
#'
#' @author EDG
#' @export
#'
#' @examples
#' schema <- chart_schema(
#'   ScatterConfig,
#'   id = "https://schema.rtemis.org/chart/scatter/v1/schema.json",
#'   title = "rtemis ScatterConfig",
#'   description = "Scatter chart."
#' )
#' names(schema[["properties"]])
chart_schema <- function(
  cls,
  id,
  title,
  description,
  complete = FALSE
) {
  check_character_scalar(id)
  check_logical_scalar(complete)
  if (!inherits(cls, "S7_class")) {
    abort(
      "`cls` must be an S7 class.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  properties <- cls@properties
  # Aborts on a class without a discriminator.
  chart_type_of(cls)
  # The chart's own properties, which are also exactly the keys an `origin` map
  # covers -- so the map's schema is built from the same list the document is.
  settable <- setdiff(names(properties), c("type", PROVENANCE_PROPS))

  defs <- chart_schema_defs()
  out <- lapply(stats::setNames(nm = names(properties)), function(nm) {
    switch(
      nm,
      # Provenance is structured, not a free map, and a record must state it:
      # see @details above.
      origin = origin_property(settable, nullable = !complete),
      writer = writer_property(nullable = !complete),
      # The theme a record was drawn with: optional in a record, so records
      # written without one stay valid, and absent from an input config.
      theme = if (complete) {
        prop_to_JSONSchema(
          prop_instance(
            Theme,
            description = paste(
              "The resolved theme the chart was drawn with. With every origin",
              "'default', the automatic light/dark theme, recorded as light."
            )
          ),
          defs,
          name = nm
        )
      },
      schema_members(cls, nm, defs)[[1L]]
    )
  })
  out <- drop_nulls(out)

  schema <- list(
    `$schema` = JSON_SCHEMA_DIALECT,
    `$id` = id,
    title = title,
    description = description,
    type = "object",
    properties = out,
    # An input config requires only the key carrying the document's shape.
    # I(): `required` is an array even when it holds one key.
    required = I(if (complete) setdiff(names(out), "theme") else "type"),
    additionalProperties = FALSE
  )
  rules <- list()
  cursor <- cls
  while (inherits(cursor, "S7_class")) {
    rules <- c(attr(cursor@validator, "schema_rules") %||% list(), rules)
    cursor <- cursor@parent
  }
  if (length(rules)) {
    schema[["allOf"]] <- rules
  }
  schema
} # /rtemis.draw::chart_schema


# The registry path of the theme schema and record.
THEME_SCHEMA_BASE <- "https://schema.rtemis.org/theme/v1/"

# %% theme_schema ----
#' Generate the theme schema
#'
#' The input form requires nothing: an empty theme is the light theme. The
#' record form, what a chart record's `theme` member holds, requires every
#' token, its `origin`, and its `writer`.
#'
#' @param id Character: The schema's `$id` URL.
#' @param complete Logical: If TRUE, the record form.
#'
#' @return Named list: The JSON Schema, ready for [jsonlite::toJSON()].
#'
#' @author EDG
#' @keywords internal
#' @noRd
theme_schema <- function(id, complete = FALSE) {
  check_character_scalar(id)
  check_logical_scalar(complete)
  properties <- Theme@properties
  defs <- chart_schema_defs()
  out <- lapply(stats::setNames(nm = names(properties)), function(nm) {
    switch(
      nm,
      origin = origin_property(THEME_TOKENS, nullable = !complete),
      writer = writer_property(nullable = !complete),
      a3 = a3_theme_schema(complete),
      schema_members(Theme, nm, defs)[[1L]]
    )
  })
  list(
    `$schema` = JSON_SCHEMA_DIALECT,
    `$id` = id,
    title = "rtemis Theme",
    description = paste(
      "The tokens of a chart theme, which every rtemis.draw backend reads:",
      "fonts, text sizes and weights, surface and text colors, the categorical",
      "palette, the sign colors, gridline style, axis spacing, legend spacing,",
      "and the annotation colors of A3 diagrams, with an ECharts theme patch.",
      "A record holds every token resolved, with its origin."
    ),
    type = "object",
    `x-rtemis` = list(
      publication = list(
        producer = "rtemis.draw",
        language = "r",
        scope = "shared",
        domain = "domain",
        class = "rtemis.draw::Theme",
        role = "document",
        kind = "config",
        order = 1L
      )
    ),
    properties = out,
    required = I(if (complete) names(out) else character()),
    additionalProperties = FALSE
  )
} # /rtemis.draw::theme_schema


# %% a3_theme_schema ----
#' JSON Schema fragment for a theme's `a3` member
#'
#' A closed object with one entry per [A3Theme] member; an absent `a3` is the
#' scheme's A3 colors. The record form requires every member, each set.
#'
#' @param complete Logical: If TRUE, the record form.
#'
#' @return Named list: JSON Schema fragment.
#'
#' @author EDG
#' @keywords internal
#' @noRd
a3_theme_schema <- function(complete = FALSE) {
  members <- schema_members(A3Theme, names(A3Theme@properties))
  if (complete) {
    members <- lapply(members, function(member) {
      member[["type"]] <- setdiff(member[["type"]], "null")
      member
    })
  }
  out <- list(
    type = "object",
    description = paste(
      "The annotation colors of A3 diagrams; an unset member is that of the",
      "theme's scheme."
    ),
    properties = members,
    additionalProperties = FALSE
  )
  if (complete) {
    out[["required"]] <- I(names(members))
  }
  out
} # /rtemis.draw::a3_theme_schema


# %% chart_type_of ----
#' Read a chart class's constant type without constructing it
#'
#' The discriminator's declaration carries its value as `const`, which avoids
#' default-constructing a class whose defaults may not form a drawable chart.
#'
#' @param cls S7 class: A [ChartConfig] subclass.
#'
#' @return Character: The chart type.
#'
#' @author EDG
#' @keywords internal
#' @noRd
chart_type_of <- function(cls) {
  type <- prop_declaration(cls@properties[["type"]])[["arguments"]][[
    "const"
  ]]
  if (is.null(type)) {
    abort(
      cls@name,
      " does not override `type` with a constant, so it cannot be dispatched ",
      "on. Declare it with prop_chart_type().",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  type
} # /rtemis.draw::chart_type_of


# %% chart_dispatcher_schema ----
#' Generate the chart family dispatcher schema
#'
#' The family's entry point: a document is a chart if it matches exactly one of
#' the leaf schemas, selected by its `type`.
#'
#' @param classes List: [ChartConfig] subclasses.
#' @param id Character: The dispatcher's `$id` URL.
#' @param leaf_ids Character: `$id` of each leaf schema, in the same order as
#'   `classes`.
#' @param title Character: Human-readable schema title.
#' @param description Character: What the family is.
#'
#' @return Named list: The JSON Schema, ready for [jsonlite::toJSON()].
#'
#' @author EDG
#' @export
#'
#' @examples
#' schema <- chart_dispatcher_schema(
#'   classes = list(ScatterConfig, BarConfig),
#'   id = "https://schemas.rtemis.org/draw/chart.schema.json",
#'   leaf_ids = c(
#'     "https://schemas.rtemis.org/draw/scatter.schema.json",
#'     "https://schemas.rtemis.org/draw/bar.schema.json"
#'   ),
#'   title = "Chart",
#'   description = "Any rtemis.draw chart."
#' )
#' schema[["properties"]][["type"]][["enum"]]
chart_dispatcher_schema <- function(
  classes,
  id,
  leaf_ids,
  title,
  description
) {
  check_character_scalar(id)
  if (length(classes) != length(leaf_ids)) {
    abort(
      "`classes` and `leaf_ids` must be the same length.",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  types <- vapply(classes, chart_type_of, character(1L))
  list(
    `$schema` = JSON_SCHEMA_DIALECT,
    `$id` = id,
    title = title,
    description = description,
    type = "object",
    properties = list(
      type = list(
        type = "string",
        enum = I(types),
        description = "Chart type; selects which chart schema applies."
      )
    ),
    required = I("type"),
    oneOf = lapply(leaf_ids, function(ref) list(`$ref` = ref))
  )
} # /rtemis.draw::chart_dispatcher_schema
