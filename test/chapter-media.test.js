const assert = require("node:assert/strict");
const { test } = require("node:test");
const resolveImageUrl = require("../src/chapter-media");

test("school charts use the raw image rather than the GitHub preview", () => {
  const url = "https://github.com/org/data/blob/main/figures/chart.png";
  assert.equal(resolveImageUrl(url), "https://raw.githubusercontent.com/org/data/main/figures/chart.png");
});

test("a nested Google Drive share link resolves to the original image", () => {
  const url = "https://lh3.googleusercontent.com/d/https://drive.google.com/file/d/example-id/view?usp=sharing";
  assert.equal(resolveImageUrl(url), "https://lh3.googleusercontent.com/d/example-id");
});

test("direct media and empty fields keep their existing values", () => {
  for (const url of ["", "media/photo.png", "https://lh3.googleusercontent.com/d/example-id", "https://example.org/audio.mp3"]) {
    assert.equal(resolveImageUrl(url), url);
  }
});
