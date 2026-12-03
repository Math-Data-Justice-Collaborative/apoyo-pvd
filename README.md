# VECINA Apoyo Comunitario / Community Support

[Open the live community support map](https://math-data-justice-collaborative.github.io/apoyo-pvd/).

This is a storymap of community resources in Providence, Rhode Island, built using the [HandsOnDataViz/leaflet-storymaps-with-google-sheets](https://github.com/HandsOnDataViz/leaflet-storymaps-with-google-sheets) repository. See step-by-step tutorial in [Hands-On Data Visualization](https://HandsOnDataViz.org/leaflet-storymaps-with-google-sheets.html).

## Map tiles and zoom

The map uses OpenStreetMap for the sheet's `CartoDB.Positron` setting and other legacy `CartoDB` providers. CARTO now requires an API key, and the OpenStreetMap tiles include visible attribution. OpenStreetMap is also the default when `Basemap Tiles` is blank. [CARTO basemap documentation](https://carto.com/basemaps/apikey/)

Selecting a resource moves the map to its chapter zoom. The plus and minus controls then change the zoom one level at a time.

## Preview and build

Serve the checked-in site from the repository root, then open [the local preview](http://127.0.0.1:8000/).

```sh
python3 -m http.server 8000 --bind 127.0.0.1
```

Use Node.js 24 and run `npm ci` in the repository root to install the locked build dependencies. Run `npm test` to check basemap selection. After changing JavaScript, run `npm run build-prod` to regenerate `dist/bundle.js`, which `index.html` loads.

Commit the rebuilt bundle with source changes. A push to `main` triggers [the GitHub Pages workflow](.github/workflows/jekyll-gh-pages.yml) to publish the checked-in site.

## Map data

The live map reads its options and resource chapters from a Google Sheet owned by WRWC. The build reads `googleDocURL` and `googleApiKey` from `.env` for Google Sheets access.

To use local data, export the two tabs to `csv/Options.csv` and `csv/Chapters.csv`. For help finding latitude and longitude coordinates, see [the Hands-On Data Visualization geocoding guide](https://handsondataviz.org/geocode.html).
