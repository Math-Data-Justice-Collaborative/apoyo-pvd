const createBasemap = require("./basemap");
const { setupSearch } = require("../scripts/search");
const mediaUrl = require("./media-url");

$(window).on("load", function () {
  const descArray = [];
  let msg = new SpeechSynthesisUtterance();
  var documentSettings = {};

  var googleDocURL = process.env.googleDocURL;

  // insert your own Google Sheets API key from https://console.developers.google.com
  // their key that we know works
  // Carrie's key
  var googleApiKey = process.env.googleApiKey;
  // console.log(googleDocURL, googleApiKey);

  // Some constants, such as default settings
  const CHAPTER_ZOOM = 15;

  // First, try reading Options.csv
  $.get("csv/Options.csv", function (options) {
    $.get("csv/Chapters.csv", function (chapters) {
      initMap($.csv.toObjects(options), $.csv.toObjects(chapters));
    }).fail(function (e) {
      alert("Found Options.csv, but could not read Chapters.csv");
    });

    // If not available, try from the Google Sheet
  }).fail(function (e) {
    var parse = function (res) {
      return Papa.parse(Papa.unparse(res[0].values), { header: true }).data;
    };

    // First, try reading data from the Google Sheet
    if (typeof googleDocURL !== "undefined" && googleDocURL) {
      if (typeof googleApiKey !== "undefined" && googleApiKey) {
        var apiUrl = "https://sheets.googleapis.com/v4/spreadsheets/";
        var spreadsheetId = googleDocURL.split("/d/")[1].split("/")[0];

        $.when(
          $.getJSON(
            apiUrl + spreadsheetId + "/values/Options?key=" + googleApiKey
          ),
          $.getJSON(
            apiUrl + spreadsheetId + "/values/Chapters?key=" + googleApiKey
          )
        ).then(function (options, chapters) {
          initMap(parse(options), parse(chapters));
        });
      } else {
        alert(
          "You load data from a Google Sheet, you need to add a free Google API key"
        );
      }
    } else {
      alert("You need to specify a valid Google Sheet (googleDocURL)");
    }
  });

  /**
   * Reformulates documentSettings as a dictionary, e.g.
   * {"webpageTitle": "Leaflet Boilerplate", "infoPopupText": "Stuff"}
   */
  function createDocumentSettings(settings) {
    for (var i in settings) {
      var setting = settings[i];
      documentSettings[setting.Setting] = setting.Customize;
    }
  }

  /**
   * Returns the value of a setting s
   * getSetting(s) is equivalent to documentSettings[constants.s]
   */
  function getSetting(s) {
    return documentSettings[constants[s]];
  }

  /**
   * Returns the value of setting named s from constants.js
   * or def if setting is either not set or does not exist
   * Both arguments are strings
   * e.g. trySetting('_authorName', 'No Author')
   */
  function trySetting(s, def) {
    s = getSetting(s);
    if (!s || s.trim() === "") {
      return def;
    }
    return s;
  }

  function initMap(options, chapters) {


    createDocumentSettings(options);

    document.title = getSetting("_mapTitle");
    $("#header").empty();
    $("#logo").empty();
    $("#header").append("<h1>" + (getSetting("_mapTitle") || "") + "</h1>");
    $("#header").append("<h2>" + (getSetting("_mapSubtitle") || "") + "</h2>");




    // Add logo
    if (getSetting("_mapLogo")) {
      $("#logo").append('<img src="' + getSetting("_mapLogo") + '" />');
      $("#top").css("height", "150px");
    } else {
      $("#logo").css("display", "none");
      $("#header").css("padding-top", "25px");
    }

    // Load tiles
    createBasemap(L, getSetting("_tileProvider")).addTo(map);

    // Add zoom controls if needed
    if (getSetting("_zoomControls") !== "off") {
      L.control
        .zoom({
          position: getSetting("_zoomControls"),
        })
        .addTo(map);
    }

    var markers = [];

    var markActiveColor = function (k) {
      /* Removes marker-active class from all markers */
      for (var i = 0; i < markers.length; i++) {
        if (markers[i] && markers[i]._icon) {
          markers[i]._icon.className = markers[i]._icon.className.replace(
            " marker-active",
            ""
          );

          if (i == k) {
            /* Adds marker-active class, which is orange, to marker k */
            markers[k]._icon.className += " marker-active";
          }
        }
      }
    };

    const chapterElements = [];
    var chapterCount = 0;

    let currentlyInFocus = 0; // integer to specify each chapter is currently in focus
    var overlay; // URL of the overlay for in-focus chapter
    var geoJsonOverlay;

    for (i in chapters) {
      var c = chapters[i];

      if (
        !isNaN(parseFloat(c["Latitude"])) &&
        !isNaN(parseFloat(c["Longitude"]))
      ) {
        var lat = parseFloat(c["Latitude"]);
        var lon = parseFloat(c["Longitude"]);

        chapterCount += 1;


        markers.push(
          L.marker([lat, lon], {
            icon: L.ExtraMarkers.icon({
              icon: "fa-number",
              number:
                c["Marker"] === "Numbered"
                  ? chapterCount
                  : c["Marker"] === "Plain"
                  ? ""
                  : c["Marker"],
              markerColor: c["Marker Color"] || "blue",
            }),
            opacity: c["Marker"] === "Hidden" ? 0 : 0.9,
            interactive: c["Marker"] === "Hidden" ? false : true,
          })
        );
      } else {
        markers.push(null);
      }

      // Add chapter container

      var container = $("<div></div>", {
        id: "container" + i,
        class: "chapter-container",
      });

      // Media 1

      // Add media and credits: YouTube, audio, or image
      var media = null;
      var mediaContainer = null;
      var media2 = null;
      var mediaContainer2 = null;

      const sourcename = "Media Credit";
      const sourcelink = "Media Credit Link";
      const medialink = mediaUrl(c["Media Link"]);

      const sourcename2 = "Services Media Credit";
      const sourcelink2 = "Services Media Credit Link";
      const medialink2 = mediaUrl(c["Media Link 2"]);

      // Add media source
      var source = "";
      if (c[sourcename]) {
        source = $("<a>", {
          text: c[sourcename],
          href: c[sourcelink],
          target: "_blank",
          class: "source",
        });
      } else {
        source = $("<div>", {
          text: c[sourcename],
          class: "source",
        });
      }

      // YouTube
      if (medialink && medialink.indexOf("youtube.com/") > -1) {
        media = $("<iframe></iframe>", {
          src: medialink,
          width: "100%",
          height: "100%",
          frameborder: "0",
          allow: "autoplay; encrypted-media",
          allowfullscreen: "allowfullscreen",
        });

        mediaContainer = $("<div></div>", {
          class: "img-container",
        })
          .append(media)
          .after(source);
      }

      // If not YouTube: either audio or image
      var mediaTypes = {
        jpg: "img",
        jpeg: "img",
        png: "img",
        tiff: "img",
        gif: "img",
        mp3: "audio",
        ogg: "audio",
        wav: "audio",
      };

      var mediaExt = medialink
        ? medialink.split(".").pop().toLowerCase()
        : "";
      var mediaType = mediaTypes[mediaExt] || "img";

      if (medialink && !mediaContainer) {
        media = $("<" + mediaType + ">", {
          src: medialink,
          controls: mediaType === "audio" ? "controls" : "",
          alt: c["Chapter"],
        });

        const enableLightbox = getSetting("_enableLightbox") === "yes";
        if (enableLightbox && mediaType === "img") {
          var lightboxWrapper = $("<a></a>", {
            "data-lightbox": medialink,
            href: medialink,
            "data-title": c["Chapter"],
            "data-alt": c["Chapter"],
          });
          media = lightboxWrapper.append(media);
        }

        mediaContainer = $("<div></div", {
          class: mediaType + "-container",
        })
          .append(media)
          .after(source);
      }

      // Add media source 2
      var source2 = "";
      if (c[sourcename2]) {
        source2 = $("<a>", {
          text: c[sourcename2],
          href: c[sourcelink2],
          target: "_blank",
          class: "source",
        });
      } else {
        source2 = $("<div>", {
          text: c[sourcename2],
          class: "source",
        });
      }

      // YouTube
      if (medialink2 && medialink2.indexOf("youtube.com/") > -1) {
        media2 = $("<iframe></iframe>", {
          src: medialink2,
          width: "100%",
          height: "100%",
          frameborder: "0",
          allow: "autoplay; encrypted-media",
          allowfullscreen: "allowfullscreen",
        });

        mediaContainer2 = $("<div></div>", {
          class: "img-container",
        })
          .append(media2)
          .after(source2);
      }

      // If not YouTube: either audio or image
      var mediaTypes = {
        jpg: "img",
        jpeg: "img",
        png: "img",
        tiff: "img",
        gif: "img",
        mp3: "audio",
        ogg: "audio",
        wav: "audio",
      };

      var mediaExt2 = medialink2
        ? medialink2.split(".").pop().toLowerCase()
        : "";
      var mediaType2 = mediaTypes[mediaExt2] || "img";

      if (medialink2 && !mediaContainer2) {
        media2 = $("<" + mediaType2 + ">", {
          src: medialink2,
          controls: mediaType2 === "audio" ? "controls" : "",
          alt: c["Chapter"],
        });

        const enableLightbox = getSetting("_enableLightbox") === "yes";
        if (enableLightbox && mediaType2 === "img") {
          var lightboxWrapper = $("<a></a>", {
            "data-lightbox": medialink2,
            href: medialink2,
            "data-title": c["Chapter"],
            "data-alt": c["Chapter"],
          });
          media2 = lightboxWrapper.append(media2);
        }

        mediaContainer2 = $("<div></div", {
          class: mediaType2 + "-container",
        })
          .append(media2)
          .after(source2);
      }
      descArray.push(c["Descripcion"]);

      function playAudio() {
        // const voices = window.speechSynthesis.getVoices();
        // msg.voice = voices[10];
        // msg.volume = 1; // From 0 to 1
        // msg.rate = 1; // From 0.1 to 10
        // msg.pitch = 2; // From 0 to 2
        msg.text = descArray[i];

        msg.lang = "es";
        speechSynthesis.speak(msg);
      }


      container
        .append('<p class="chapter-header">' + c["Resource"] + "</p>")
        .append('<p class="chapter-address">' + c["Address"] + "</p>")
        .append('<p class="chapter-phone">' + c["Phone Number"] + "</p>")
        .append(mediaContainer)
        .append(source)
        .append(mediaContainer2)
        .append(source2)
        .append('<h2 class="translate-title"> Descripción </h2>')
        .append(
          `<button class='listen listen-${i} ' ><span>Escucha</span> <svg xmlns="http://www.w3.org/2000/svg" width="12" height="12" viewBox="0 0 24 24"><path d="M6 7l8-5v20l-8-5v-10zm-6 10h4v-10h-4v10zm20.264-13.264l-1.497 1.497c1.847 1.783 2.983 4.157 2.983 6.767 0 2.61-1.135 4.984-2.983 6.766l1.498 1.498c2.305-2.153 3.735-5.055 3.735-8.264s-1.43-6.11-3.736-8.264zm-.489 8.264c0-2.084-.915-3.967-2.384-5.391l-1.503 1.503c1.011 1.049 1.637 2.401 1.637 3.888 0 1.488-.623 2.841-1.634 3.891l1.503 1.503c1.468-1.424 2.381-3.309 2.381-5.394z"/></svg></button>`
        )
        .append(`<button class='stop stop-${i}' >Parar Escuchando</button>`)
        .append('<p class="description">' + c["Descripcion"] + "</p>")

        .append('<h2 class="translate-title">English Translation</h2>')
        .append('<p class="description">' + c["Description"] + "</p>");

      // A removed photo must not leave a blank panel or hide its credit.
      container.find(".img-container img").one("error", function () {
        $(this).closest(".img-container").remove();
      });
      chapterElements.push(container[0]);
      $("#contents").append(container);
    }

    descArray.forEach((text, i) => {
      $(`.stop-${i}`).hide();
      $(`.listen-${i}`).on("click", function () {
        msg.text = text;
        msg.lang = "es";
        speechSynthesis.speak(msg);
        $(`.stop-${i}`).show();
      });

      $(`.stop-${i}`).on("click", function () {
        $(`.stop-${i}`).hide();
        speechSynthesis.cancel();
      });
    });

    changeAttribution();

    /* Change image container heights */
    imgContainerHeight = parseInt(getSetting("_imgContainerHeight"));
    if (imgContainerHeight > 0) {
      $(".img-container").css({
        height: imgContainerHeight + "px",
        "max-height": imgContainerHeight + "px",
      });
    }

    const contents = $("#contents");
    function selectChapter(index) {
      clearSearch();
      currentlyInFocus = null;
      contents.stop().scrollTop(chapterElements[index].offsetTop).trigger("scroll");
    }

    const clearSearch = setupSearch(chapterElements, markers, selectChapter);

    contents.on("scroll", function () {
      const currentPosition = contents.scrollTop();
      $("#title").css("opacity", 1 - Math.min(1, currentPosition / 100));

      // Filtering and late image loads change the chapters' positions.
      const firstVisible = chapterElements.findIndex(chapter => !chapter.hidden);
      for (let i = chapterElements.length - 1; i >= 0; i--) {
        const chapter = chapterElements[i];
        if (!chapter.hidden && (i === firstVisible || chapter.offsetTop <= currentPosition + 1)) {
          if (currentlyInFocus === i) break;
          location.hash = i + 1;
          $(".chapter-container").removeClass("in-focus");
          $(chapterElements[i]).addClass("in-focus").removeClass("out-focus");

          currentlyInFocus = i;
          markActiveColor(currentlyInFocus);

          // Remove overlay tile layer if needed
          if (map.hasLayer(overlay)) {
            map.removeLayer(overlay);
          }

          // Remove GeoJson Overlay tile layer if needed
          if (map.hasLayer(geoJsonOverlay)) {
            map.removeLayer(geoJsonOverlay);
          }

          var c = chapters[i];

          // Add chapter's overlay tiles if specified in options
          if (c["Overlay"]) {
            var opacity = parseFloat(c["Overlay Transparency"]) || 1;
            var url = c["Overlay"];

            if (url.split(".").pop() === "geojson") {
              $.getJSON(url, function (geojson) {
                overlay = L.geoJson(geojson, {
                  style: function (feature) {
                    return {
                      fillColor: feature.properties.fillColor || "#ffffff",
                      weight: feature.properties.weight || 1,
                      opacity: feature.properties.opacity || opacity,
                      color: feature.properties.color || "#cccccc",
                      fillOpacity: feature.properties.fillOpacity || 0.5,
                    };
                  },
                }).addTo(map);
              });
            } else {
              overlay = L.tileLayer(c["Overlay"], { opacity: opacity }).addTo(
                map
              );
            }
          }

          if (c["GeoJSON Overlay"]) {
            $.getJSON(c["GeoJSON Overlay"], function (geojson) {
              // Parse properties string into a JS object
              var props = {};

              if (c["GeoJSON Feature Properties"]) {
                var propsArray = c["GeoJSON Feature Properties"].split(";");
                var props = {};
                for (var p in propsArray) {
                  if (propsArray[p].split(":").length === 2) {
                    props[propsArray[p].split(":")[0].trim()] = propsArray[p]
                      .split(":")[1]
                      .trim();
                  }
                }
              }

              geoJsonOverlay = L.geoJson(geojson, {
                style: function (feature) {
                  return {
                    fillColor:
                      feature.properties.fillColor ||
                      props.fillColor ||
                      "#ffffff",
                    weight: feature.properties.weight || props.weight || 1,
                    opacity: feature.properties.opacity || props.opacity || 0.5,
                    color: feature.properties.color || props.color || "#cccccc",
                    fillOpacity:
                      feature.properties.fillOpacity ||
                      props.fillOpacity ||
                      0.5,
                  };
                },
              }).addTo(map);
            });
          }

          // Fly to the new marker destination if latitude and longitude exist
          if (c["Latitude"] && c["Longitude"]) {
            const chapterZoom = Number.parseFloat(c["Zoom"]);
            const zoom = Number.isFinite(chapterZoom) ? chapterZoom : CHAPTER_ZOOM;
            map.flyTo([c["Latitude"], c["Longitude"]], zoom, {
              animate: true,
              duration: 2, // default is 2 seconds
            });
          }
          break;
        }
      }
    });

    $("#contents").append(
      " \
      <div id='space-at-the-bottom'> \
        <a href='#top'>  \
          <i class='fa fa-chevron-up'></i></br> \
          <small>Top</small>  \
        </a> \
      </div> \
    "
    );

    /* Generate a CSS sheet with cosmetic changes */
    $("<style>")
      .prop("type", "text/css")
      .html(
        "\
      #narration, #title {\
        background-color: " +
          trySetting("_narrativeBackground", "white") +
          "; \
        color: " +
          trySetting("_narrativeText", "black") +
          "; \
      }\
      a, a:visited, a:hover {\
        color: " +
          trySetting("_narrativeLink", "blue") +
          " \
      }\
      .in-focus {\
        background-color: " +
          trySetting("_narrativeActive", "#f0f0f0") +
          " \
      }"
      )
      .appendTo("head");

    endPixels = parseInt(getSetting("_pixelsAfterFinalChapter"));
    if (endPixels > 100) {
      $("#space-at-the-bottom").css({
        height: endPixels / 2 + "px",
        "padding-top": endPixels / 2 + "px",
      });
    }

    //=================== Add markers to the map ================================
    var bounds = [];
    for (i in markers) {
      if (markers[i]) {
        markers[i].addTo(map);
        const index = Number(i);
        markers[i].on("click", () => selectChapter(index));
        bounds.push(markers[i].getLatLng());
      }
    }
    map.fitBounds(bounds);

    $("#map, #narration, #title").css("visibility", "visible");
    $("div.loader").css("visibility", "hidden");

    $("div#container0").addClass("in-focus");
    markActiveColor(0);
    const initialChapter = Number(location.hash.slice(1)) - 1;
    if (chapterElements[initialChapter]) selectChapter(initialChapter);

    // Add Google Analytics if the ID exists
    var ga = getSetting("_googleAnalytics");
    if (ga && ga.length >= 10) {
      var gaScript = document.createElement("script");
      gaScript.setAttribute(
        "src",
        "https://www.googletagmanager.com/gtag/js?id=" + ga
      );
      document.head.appendChild(gaScript);

      window.dataLayer = window.dataLayer || [];
      function gtag() {
        dataLayer.push(arguments);
      }
      gtag("js", new Date());
      gtag("config", ga);
    }
  }

  /**
   * Changes map attribution (author, GitHub repo, email etc.) in bottom-right
   */
  function changeAttribution() {
    var attributionHTML = $(".leaflet-control-attribution")[0].innerHTML;
    var credit =
      'View <a href="' +
      // Show Google Sheet URL if the variable exists and is not empty, otherwise link to Chapters.csv
      (typeof googleDocURL !== "undefined" && googleDocURL
        ? googleDocURL
        : "./csv/Chapters.csv") +
      '" target="_blank">data</a>';

    var name = getSetting("_authorName");
    var url = getSetting("_authorURL");

    if (name && url) {
      if (url.indexOf("@") > 0) {
        url = "mailto:" + url;
      }
      credit += ' by <a href="' + url + '">' + name + "</a> | ";
    } else if (name) {
      credit += " by " + name + " | ";
    } else {
      credit += " | ";
    }

    credit += 'View <a href="' + getSetting("_githubRepo") + '">code</a>';
    if (getSetting("_codeCredit")) credit += " by " + getSetting("_codeCredit");
    credit += " with ";
    $(".leaflet-control-attribution")[0].innerHTML = credit + attributionHTML;
  }
});
