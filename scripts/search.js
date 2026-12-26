// Match chapters and Leaflet markers by their shared index, including chapters
// without a marker. Hidden markers must stay hidden throughout a search.
function filterResources(chapters, markers, value) {
  const query = value.trim().toLowerCase();
  const matches = [];
  chapters.forEach((chapter, index) => {
    const match = chapter.textContent.toLowerCase().includes(query);
    chapter.hidden = !match;
    if (match) matches.push(index);

    const marker = markers[index];
    if (marker && marker.options.interactive) {
      marker.setOpacity(query ? (match ? 1 : 0.3) : 0.9);
    }
  });
  return matches;
}

function setupSearch(chapters, markers, selectChapter) {
  const input = document.getElementById("search-input");
  const clearButton = document.getElementById("magnifying");
  const results = document.getElementById("search-results");
  const bar = document.getElementById("search-bar");

  function updateSearch() {
    const matches = filterResources(chapters, markers, input.value);
    const searching = !!input.value.trim();
    clearButton.hidden = !searching;
    results.hidden = !searching;
    results.replaceChildren();
    if (!searching) return;

    if (!matches.length) {
      const empty = document.createElement("p");
      empty.textContent = "Sin resultados / No results";
      results.append(empty);
    }

    for (const index of matches) {
      const button = document.createElement("button");
      button.type = "button";
      button.className = "search-result-item";
      const chapter = chapters[index];
      for (const selector of [".chapter-header", ".chapter-address", ".chapter-phone"]) {
        const line = document.createElement(selector === ".chapter-header" ? "strong" : "div");
        line.textContent = chapter.querySelector(selector).textContent;
        button.append(line);
      }
      button.addEventListener("click", () => selectChapter(index));
      results.append(button);
    }
  }

  function clearSearch() {
    input.value = "";
    updateSearch();
  }

  input.addEventListener("input", updateSearch);
  input.addEventListener("focus", () => {
    results.hidden = !input.value.trim();
  });
  input.addEventListener("keydown", event => {
    if (event.key === "Escape") clearSearch();
  });
  clearButton.addEventListener("click", () => {
    clearSearch();
    input.focus();
  });
  document.addEventListener("click", event => {
    if (!bar.contains(event.target)) results.hidden = true;
  });
  return clearSearch;
}

module.exports = { setupSearch, filterResources };
