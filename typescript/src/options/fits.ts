// Written by r/data-raw/generate_options.R from the config classes: run `just ts-options`.
import type { FitOptions } from "./types.ts";

/** The arguments of `fit_params` by the `fit` that takes them, with their defaults. */
export const FIT_OPTIONS: FitOptions = {
  glm: {},
  polynomial: {
    degree: { type: "integer", minimum: 1, description: "Degree of the polynomial.", default: 3 },
  },
  loess: {
    span: {
      type: "number",
      exclusiveMinimum: 0,
      description:
        "Share of the points in each local regression. Above 1, every point takes part, with weights that differ less.",
      default: 0.75,
    },
  },
  gam: {
    k: {
      type: "integer",
      minimum: 3,
      description:
        "Basis dimension of each smooth term: the curve has at most k - 1 degrees of freedom, and x needs at least k distinct values.",
      default: 10,
    },
    engine: {
      type: "string",
      enum: ["mgcv", "pygam", "statsmodels"],
      minLength: 1,
      description: "Implementation of the additive model. rtemis.draw fits with mgcv.",
      default: "mgcv",
    },
  },
};
