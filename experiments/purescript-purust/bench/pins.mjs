// usage: node pins.mjs BOOTSTRAP_SOURCES.json SPAGO.yaml
// Moves the library ports a manifest names to the commits that this purust
// records in its bootstrap-sources.json. No change at purust 1.0.0.
import { readFileSync, writeFileSync } from "node:fs";
const [sources, manifest] = process.argv.slice(2);
const revs = Object.values(JSON.parse(readFileSync(sources, "utf8")).libraries);
const before = readFileSync(manifest, "utf8");
const after = before.replace(/git: (\S+)\n(\s+)ref: (\S+)/g, (_, url, indent, ref) => {
  const rev = revs.find((l) => l.url === url)?.rev;
  if (!rev) console.error(`no pin for ${url}: kept at ${ref}`);
  else if (rev !== ref) console.error(`${url}: ${ref} -> ${rev}`);
  return `git: ${url}\n${indent}ref: ${rev ?? ref}`;
});
writeFileSync(manifest, after);
