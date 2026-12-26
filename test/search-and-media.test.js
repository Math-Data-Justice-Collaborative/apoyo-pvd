const assert = require("node:assert/strict");
const { test } = require("node:test");
const { filterResources } = require("../scripts/search");
const mediaUrl = require("../src/media-url");

test("resources and corresponding markers share the search state and reset together", () => {
  const chapters = ["Centro de ayuda", "Chapter without coordinates", "Escuela", "Hidden"].map(
    textContent => ({ textContent })
  );
  const marker = (interactive = true) => ({
    options: { interactive },
    opacity: interactive ? 0.9 : 0,
    setOpacity(value) { this.opacity = value; },
  });
  const markers = [marker(), null, marker(), marker(false)];

  assert.deepEqual(filterResources(chapters, markers, "  ESCUELA  "), [2]);
  assert.deepEqual(chapters.map(chapter => chapter.hidden), [true, true, false, true]);
  assert.deepEqual(markers.map(marker => marker?.opacity), [0.3, undefined, 1, 0]);

  assert.deepEqual(filterResources(chapters, markers, "missing"), []);
  assert.ok(chapters.every(chapter => chapter.hidden));

  assert.deepEqual(filterResources(chapters, markers, ""), [0, 1, 2, 3]);
  assert.ok(chapters.every(chapter => !chapter.hidden));
  assert.deepEqual(markers.map(marker => marker?.opacity), [0.9, undefined, 0.9, 0]);
});

test("placeholder and sharing-page URLs are skipped while real photo URLs survive", () => {
  assert.equal(mediaUrl("https://lh3.googleusercontent.com/d/"), "");
  assert.equal(mediaUrl("https://images.app.goo.gl/example"), "");
  assert.equal(mediaUrl(undefined), "");
  assert.equal(mediaUrl("https://lh3.googleusercontent.com/d/example"), "https://lh3.googleusercontent.com/d/example");
  assert.equal(mediaUrl("media/photo.jpg"), "media/photo.jpg");
});
