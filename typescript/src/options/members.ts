/** The names of the members of a config, from its defaults, in the order of the R class. */
export function membersOf<T extends object>(defaults: T): readonly (keyof T & string)[] {
  return Object.freeze(Object.keys(defaults) as (keyof T & string)[]);
}
