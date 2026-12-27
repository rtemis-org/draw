/**
 * Columns by name: an object from column name to the column's values, as an
 * array or a typed array (rtemislive reads numeric columns from Arrow as
 * `Float64Array`, with missing values as `NaN`).
 */
export type ColumnarSource = Readonly<Record<string, ArrayLike<unknown>>>;

/**
 * A tabular chart's data: the columns the config binds, and the level order of
 * any categorical column among them.
 */
export interface TabularData {
  readonly columns: ColumnarSource;
  /** Level order of categorical columns, by column name. */
  readonly levels?: Readonly<Record<string, readonly string[]>>;
  /** The type of a column whose values are not read as stored, by column name. */
  readonly types?: Readonly<Record<string, ColumnType>>;
  /**
   * Column holding the number of rows each row stands for, when the host has
   * combined rows. A chart that counts rows sums it; unset, each row is one.
   */
  readonly frequency?: string;
}

/**
 * A column type the data declares. `"time"`: a date or date-time, held as
 * epoch milliseconds of its wall-clock reading in UTC, or as ISO 8601 text
 * whose wall-clock fields are read and whose offset is ignored.
 */
export type ColumnType = "time";

/** Whether the data declares a column as a time. */
export function isTime(data: Pick<TabularData, "types">, name: string): boolean {
  return Boolean(data.types && Object.hasOwn(data.types, name) && data.types[name] === "time");
}

/**
 * The level order of a column, or `undefined` for a column without one. Only
 * the object's own names are read: a column named "toString" would otherwise
 * find the method that every object inherits.
 */
export function levelsOf(data: TabularData, name: string): readonly string[] | undefined {
  return data.levels && Object.hasOwn(data.levels, name) ? data.levels[name] : undefined;
}

const ISO_TIME = /^(\d{4})-(\d{2})-(\d{2})(?:[T ](\d{2}):(\d{2})(?::(\d{2})(?:\.(\d+))?)?)?/;

/**
 * A time cell as epoch milliseconds of its wall-clock reading in UTC, or
 * `null` for a missing or unreadable one. Charts place and label times in UTC,
 * so a time reads the same wherever it is viewed.
 */
export function timeMs(value: unknown): number | null {
  if (typeof value === "number") return Number.isFinite(value) ? value : null;
  if (typeof value !== "string") return null;
  const m = ISO_TIME.exec(value);
  if (!m) return null;
  const [, y, mo, d, h, mi, s, frac] = m;
  const ms = frac ? Math.round(Number(`0.${frac}`) * 1000) : 0;
  return Date.UTC(
    Number(y),
    Number(mo) - 1,
    Number(d),
    Number(h ?? 0),
    Number(mi ?? 0),
    Number(s ?? 0),
    ms,
  );
}

/** A time as text in UTC: the date at midnight, otherwise the date and the time. */
export function timeLabel(ms: number): string {
  const iso = new Date(ms).toISOString();
  if (ms % 86_400_000 === 0) return iso.slice(0, 10);
  return `${iso.slice(0, 10)} ${iso.slice(11, ms % 1000 === 0 ? 19 : 23)}`;
}

/** Whether a cell holds no value: `null`, `undefined`, or `NaN`. */
const isMissing = (v: unknown) => v === null || v === undefined || Number.isNaN(v);

/**
 * A number as a chart compares it: at 15 significant digits, so that 0.3 and
 * 0.1 + 0.2 are one category, and a whole number up to 2^53 as it is.
 */
export function chartNumber(v: number): number {
  return isWhole(v) || !Number.isFinite(v) ? v : Number(v.toPrecision(15));
}

/** Whether a number is whole and at most 2^53, so that a double holds it exactly. */
export const isWhole = (v: number) => Number.isInteger(v) && Math.abs(v) <= 2 ** 53;

/** The text that names a category: a number's by {@link chartNumber}. */
export const categoryText = (v: unknown) => String(typeof v === "number" ? chartNumber(v) : v);

/**
 * The values of a column as text; a number's by {@link chartNumber}, and a time
 * column's as {@link timeLabel}. A missing value is `null`, apart from the text
 * "NA" or "null" of a category.
 */
export function textColumn(data: TabularData, name: string, member: string): (string | null)[] {
  const time = isTime(data, name);
  // Fractional numbers repeat in a column of categories, and rounding one costs
  // more than finding it.
  const known = new Map<number, string>();
  return column(data.columns, name, member).map((v) => {
    if (isMissing(v)) return null;
    if (typeof v === "number" && !time && !isWhole(v)) {
      let text = known.get(v);
      if (text === undefined) {
        text = categoryText(v);
        known.set(v, text);
      }
      return text;
    }
    const ms = time ? timeMs(v) : null;
    return ms === null ? String(v) : timeLabel(ms);
  });
}

/**
 * The values of a column as text, or an error naming the first row without one;
 * `what` is what the column holds.
 */
export function completeText(
  data: TabularData,
  name: string,
  member: string,
  what: string,
): string[] {
  return textColumn(data, name, member).map((v, i) => {
    if (v === null) {
      throw new Error(
        `Column '${name}' (config member '${member}') must hold ${what} in every row; row ${i + 1} is missing.`,
      );
    }
    return v;
  });
}

/**
 * The distinct values of a column in level order: the levels that occur, then
 * values not among the levels in order of appearance. A missing value is none.
 */
export function distinct(values: readonly (string | null)[], levels?: readonly string[]): string[] {
  const seen = new Set(values.filter((v) => v !== null));
  const ordered = (levels ?? []).filter((level) => seen.has(level));
  const known = new Set(ordered);
  return [...ordered, ...[...seen].filter((v) => !known.has(v))];
}

/** The rows of each value of a column, in row order, among `rows` where given. */
export function rowsByValue<T>(
  values: readonly T[],
  rows: readonly number[] = values.map((_, row) => row),
): Map<T, number[]> {
  const found = new Map<T, number[]>();
  for (const row of rows) {
    const value = values[row] as T;
    const own = found.get(value);
    if (own) own.push(row);
    else found.set(value, [row]);
  }
  return found;
}

/** A config member that names one or more columns, as JSON may carry it. */
export type ColumnNames = string | readonly string[];

/**
 * The values of a column as an array, or an error naming the column and the
 * member. A typed array is copied, so mapping it to text keeps the text.
 */
export function column(source: ColumnarSource, name: string, member: string): readonly unknown[] {
  const values = Object.hasOwn(source, name) ? source[name] : undefined;
  if (values === undefined) {
    throw new Error(`Column '${name}' (config member '${member}') is not in the data.`);
  }
  return Array.isArray(values) ? (values as readonly unknown[]) : Array.from(values);
}

/** A one-or-many member as an array; a JSON scalar is one element. */
export function asArray<T>(value: T | readonly T[] | null | undefined): readonly T[] {
  if (value === null || value === undefined) return [];
  return Array.isArray(value) ? (value as readonly T[]) : [value as T];
}

/** A numeric cell, or `null` for a missing or non-finite one. */
export function numberOrNull(value: unknown): number | null {
  return typeof value === "number" && Number.isFinite(value) ? value : null;
}
