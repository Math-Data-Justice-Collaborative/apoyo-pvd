const assert = require("node:assert/strict");
const test = require("node:test");
const createBasemap = require("../src/basemap");

const leaflet = {
  tileLayer(url, options) {
    return { url, options };
  },
};

leaflet.tileLayer.provider = (provider, options) => ({ provider, options });

test("the live spreadsheet's CARTO setting uses attributed OpenStreetMap tiles", () => {
  const layer = createBasemap(leaflet, "CartoDB.Positron");

  assert.equal(layer.url, "https://tile.openstreetmap.org/{z}/{x}/{y}.png");
  assert.equal(layer.options.maxZoom, 18);
  assert.match(layer.options.attribution, /openstreetmap\.org\/copyright/);
  assert.match(layer.options.attribution, /OpenStreetMap<\/a> contributors/);
});

test("an empty or standard OpenStreetMap setting uses the same tile layer", () => {
  const defaultLayer = createBasemap(leaflet);

  assert.equal(defaultLayer.url, "https://tile.openstreetmap.org/{z}/{x}/{y}.png");
  assert.deepEqual(createBasemap(leaflet, " "), defaultLayer);
  assert.deepEqual(createBasemap(leaflet, "OpenStreetMap"), defaultLayer);
  assert.deepEqual(createBasemap(leaflet, "OpenStreetMap.Mapnik"), defaultLayer);
});

test("an alternate provider remains selectable with the existing zoom limit", () => {
  assert.deepEqual(createBasemap(leaflet, "OpenTopoMap"), {
    provider: "OpenTopoMap",
    options: { maxZoom: 18 },
  });
});
