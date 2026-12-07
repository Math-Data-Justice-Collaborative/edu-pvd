const assert = require("node:assert/strict");
const { readFileSync } = require("node:fs");
const { resolve } = require("node:path");
const { test } = require("node:test");

const root = resolve(__dirname, "..");
const mapScripts = [
  "scripts/map-bootstrap.js",
  "markers/leaflet.extra-markers.min.js",
  "scripts/constants.js",
  "scripts/jquery.csv.js",
];

for (const filename of ["index.html", "index-new.html"]) {
  test(`${filename} loads the map dependencies after the map container`, () => {
    const html = readFileSync(resolve(root, filename), "utf8");
    const mapStart = html.indexOf('<div id="map">');
    assert.ok(mapStart >= 0, "map container is present");

    for (const script of mapScripts) {
      assert.ok(html.indexOf(`src="${script}"`) > mapStart, `${script} loads after the container`);
    }
  });
}
