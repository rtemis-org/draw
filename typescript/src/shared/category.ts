/**
 * The labels of a category axis: what the config asks of them, and how the
 * builders pass it to `fitCategoryLabels()`, which places them in the pixels
 * that the plot has.
 */
import { BAR_DEFAULTS } from "../options/defaults.ts";

/** The category label member of a config. */
export interface CategoryLabelMember {
  /**
   * Angle in degrees of the labels of a horizontal category axis where they do
   * not all fit level. Default 90.
   */
  readonly category_label_angle?: 45 | 90;
}

/** The default angle in degrees of labels that do not all fit level. */
export const CATEGORY_LABEL_ANGLE: number = BAR_DEFAULTS.category_label_angle;

/** The member of a category axis that holds its angle, where it is not the default. */
export function categoryLabels({ category_label_angle: angle }: CategoryLabelMember): {
  rtemisLabelAngle?: number;
} {
  return angle == null || angle === CATEGORY_LABEL_ANGLE ? {} : { rtemisLabelAngle: angle };
}
