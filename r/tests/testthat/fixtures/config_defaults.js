// config_defaults.js
// Builds each request with the config that R sends, and with the members at
// their R default left out, which the builder then fills in. Writes the types
// of the requests, and for each member whose defaults differ its type and name.
const fs = require("node:fs");
const [input, bundle] = process.argv.slice(2);
const { builders } = require(bundle);
const { cases } = JSON.parse(fs.readFileSync(input, "utf8"));
const out = { types: [], differ: [] };
for (const { type, data, config, appearance, defaults } of cases) {
  const build = (members) => {
    try {
      return JSON.stringify(builders[type](JSON.parse(data), members, appearance));
    } catch (e) {
      return `Error: ${e.message}`;
    }
  };
  const whole = build(config);
  if (whole.startsWith("Error")) throw new Error(`${type}: ${whole}`);
  out.types.push(type);
  for (const name of defaults) {
    const { [name]: _, ...rest } = config;
    if (build(rest) !== whole) out.differ.push(`${type}: ${name}`);
  }
}
process.stdout.write(JSON.stringify(out));
