library(leaflet)
library(htmlwidgets)
library(htmltools)
library(base64enc)
library(geojsonsf)
library(sf)

# --- STEP 1: LOAD & PREPARE DATA ---
if (!file.exists("in_boundary.json")) stop("Error: 'in_boundary.json' missing.")

# 1. Load Boundary
in_simple <- read_sf("in_boundary.json")
india_json_str <- sf_geojson(in_simple)

# 2. Load Icon
encode_svg <- function(path) {
  if (!file.exists(path)) stop(paste("Missing file at:", path))
  paste0("data:image/svg+xml;base64,", base64encode(path))
}
marker_uri <- encode_svg("www/icons/Map_marker.svg")
marker_blue_uri <- encode_svg("www/icons/blue-marker.svg")

# 3. Bundle Data
map_data_bundle <- list(
  marker = marker_uri,
  markerBlue = marker_blue_uri
)

# --- STEP 2: JAVASCRIPT LOGIC ---
js_logic <- "
  function(el, x, bundledData) {
    var map = this;
    var markerIcon = bundledData.marker;
    var markerBlueIcon = bundledData.markerBlue;

    // --- HELPERS: popup content ---
    function esc(s){
      if (s === null || s === undefined) return '';
      return String(s)
        .replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;')
        .replace(/\"/g,'&quot;');
    }
    function isUrl(s){
      if (s === null || s === undefined) return false;
      var t = String(s).trim().toLowerCase();
      return t.indexOf('http://') === 0 || t.indexOf('https://') === 0;
    }
    function typeTag(t){
      if (!t) return '';
      var s = String(t).toLowerCase();
      if (s.indexOf('fac') > -1) return ' (F)';
      if (s.indexOf('stu') > -1) return ' (S)';
      return '';
    }
    function sizeLabel(a){
      if (a === null || a === undefined || String(a).trim() === '') return '';
      var s = String(a).toLowerCase();
      // Single numeric value (e.g. '45', '300 acres')?
      var digits = s.replace(/[^0-9.]/g, '');
      var isRange = s.indexOf('-') > -1 || s.indexOf('to') > -1;
      if (digits !== '' && !isRange) {
        var n = parseFloat(digits);
          if (!isNaN(n)) {
          if (n < 20)  return 'Small Campus';
          if (n <= 200) return 'Medium Campus';
          return 'Large Campus';
        }
      }
      // Categorical text from the form dropdown
      if (s.indexOf('less') > -1 || s.indexOf('below') > -1 || s.indexOf('<20') > -1 || s.indexOf('< 20') > -1) return 'Small';
      if (s.indexOf('200') > -1 && (s.indexOf('+') > -1 || s.indexOf('more') > -1 || s.indexOf('above') > -1 || s.indexOf('over') > -1 || s.indexOf('greater') > -1)) return 'Large';
      if (s.indexOf('20') > -1 && s.indexOf('200') > -1) return 'Medium';
      // Unknown format -> show the original so no info is lost
      return String(a).trim();
    }
    function coordRow(name, email, type){
      if (!name && !email) return '';
      var links = '';
      if (email) links += '<a class=\"cbr-chip\" href=\"mailto:'+esc(email)+'\" title=\"Email\">&#9993;</a>';
      var label = esc(name || 'Coordinator') + typeTag(type);
      return '<div class=\"cbr-coord\">' +
               '<span class=\"cbr-coord-name\">'+label+'</span>' +
               '<span class=\"cbr-coord-links\">'+links+'</span>' +
             '</div>';
    }
    function buildPopup(p){
      var html = '<div class=\"cbr-hover-card\">';

      // Title (linked to website if present)
      var title = esc(p.campus);
      if (isUrl(p.web)) title = '<a href=\"'+esc(p.web)+'\" target=\"_blank\" rel=\"noopener\">'+title+'</a>';
      html += '<div class=\"cbr-title\">'+title+'</div>';

      // Subtitle: State . Size
      var subParts = [];
      if (p.state) subParts.push(esc(p.state));
      var sz = sizeLabel(p.area);
      if (sz) subParts.push(esc(sz));
      if (subParts.length) html += '<div class=\"cbr-sub\">'+subParts.join(' &middot; ')+'</div>';

      // Coordinators
      var coords = coordRow(p.coordinator1, p.email1, p.type1) +
                   coordRow(p.coordinator2, p.email2, p.type2);
      if (coords) html += '<div class=\"cbr-divider\"></div><div class=\"cbr-coord-wrap\">'+coords+'</div>';

      // Action pills (only real URLs)
      var pills = '';
      if (isUrl(p.gmap))  pills += '<a class=\"cbr-pill\" href=\"'+esc(p.gmap)+'\" target=\"_blank\" rel=\"noopener\">Map</a>';
      if (isUrl(p.web))   pills += '<a class=\"cbr-pill\" href=\"'+esc(p.web)+'\" target=\"_blank\" rel=\"noopener\">Website</a>';
      if (isUrl(p.ebird)) pills += '<a class=\"cbr-pill\" href=\"'+esc(p.ebird)+'\" target=\"_blank\" rel=\"noopener\">eBird</a>';
      if (isUrl(p.inat))  pills += '<a class=\"cbr-pill\" href=\"'+esc(p.inat)+'\" target=\"_blank\" rel=\"noopener\">iNaturalist</a>';
      if (pills) html += '<div class=\"cbr-divider\"></div><div class=\"cbr-pills\">'+pills+'</div>';

      html += '</div>';
      return html;
    }

    // 1. ADD CONTROLS
    L.control.zoom({ position: 'topright' }).addTo(map);
    
    var recenter = L.control({position: 'topright'});
    recenter.onAdd = function(map) {
      var div = L.DomUtil.create('div', 'leaflet-bar leaflet-control');
      div.innerHTML = '<a href=\"#\" title=\"Reset View\" style=\"background-color: white; width: 30px; height: 30px; line-height: 30px; text-align: center; display: block; cursor: pointer; color: black; font-size: 22px; font-weight: bold; text-decoration: none;\">&#8962;</a>';
      div.onclick = function(e) {
        L.DomEvent.stopPropagation(e);
        L.DomEvent.preventDefault(e);
        map.setView([22.5937, 78.9629], 5);
      };
      return div;
    };
    recenter.addTo(map);

    var dashboard = L.control({position: 'topleft'});
    dashboard.onAdd = function (map) {
      var div = L.DomUtil.create('div', 'stats-dashboard');
      div.innerHTML =
        '<div class=\"stat-item\"><div class=\"stat-value\" id=\"dash-campuses\">--</div><div class=\"stat-label\" id=\"dash-campuses-label\">Campuses</div></div>' +
        '<div class=\"stat-item\"><div class=\"stat-value\" id=\"dash-states\">--</div><div class=\"stat-label\">States + UTs</div></div>' +
        '<div class=\"stat-updated\" id=\"dash-updated\"></div>';
      return div;
    };
    dashboard.addTo(map);

    // 2. FETCH DATA
    var baseUrl = 'https://raw.githubusercontent.com/birdcountindia/cbr-map/main/';

    // Last updated: last_update.txt is rewritten by the pipeline on every data push,
    // e.g. '2026-12-17 06:02:29.97' (IST). Parsed by hand so the browser's time zone
    // doesn't shift it.
    fetch(baseUrl + 'last_update.txt', {cache: 'no-store'}).then(r => r.text()).then(function (t) {
      var m = t.trim().match(/^(\\d{4})-(\\d{2})-(\\d{2})[ T](\\d{2}):(\\d{2})/);
      if (!m) return;
      var mon = ['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec'][+m[2] - 1];
      // Two lines: 'Updated 17 Dec 2026' / '06:02 IST'
      document.getElementById('dash-updated').innerHTML =
        'Updated ' + (+m[3]) + ' ' + mon + ' ' + m[1] + '<br>' + m[4] + ':' + m[5] + ' IST';
    }).catch(function () {});

    // Dashboard numbers follow the selected view, counted from the same data
    // as the markers on screen:
    //   all           - every campus, dark green
    //   registered    - registered but not participating, red
    //   participating - participating campuses, blue
    var VIEW_STYLE = {
      all:           { color: '#1b5e20', label: 'Campuses' },
      registered:    { color: '#e74c3c', label: 'Registered' },
      participating: { color: '#2f80ed', label: 'Participating' }
    };
    var viewCounts = null;
    function countView(features) {
      var states = {};
      features.forEach(function (f) {
        var s = String(f.properties.state || '').trim().toLowerCase();
        if (s) states[s] = true;
      });
      return { campuses: features.length, states: Object.keys(states).length };
    }
    function updateDashboard(view) {
      var st = VIEW_STYLE[view];
      var elC = document.getElementById('dash-campuses');
      var elS = document.getElementById('dash-states');
      document.getElementById('dash-campuses-label').innerText = st.label;
      elC.style.color = st.color;
      elS.style.color = st.color;
      if (!viewCounts) return;
      elC.innerText = viewCounts[view].campuses;
      elS.innerText = viewCounts[view].states + ' out of 36';
    }

    // 3. CAMPUS MARKERS
    // Red  = registered (campuses.json, all campuses)
    // Blue = participating (participating.json, subset of registered)
    // 'all' view: red for registered-only + blue for participating
    function makeLayer(data, iconUrl, filterFn) {
      return L.geoJson(data, {
        filter: filterFn,
        pointToLayer: function (feature, latlng) {
          var isMobile = window.innerWidth < 600;
          var iconSize = isMobile ? [50, 50] : [40, 40];
          return L.marker(latlng, {
            icon: L.icon({
              iconUrl: iconUrl,
              iconSize: iconSize,
              iconAnchor: [iconSize[0]/2, iconSize[1]]
            })
          });
        },
        onEachFeature: function (f, l) {
          l.bindPopup(buildPopup(f.properties), {
            className: 'cbr-hover-popup',
            closeButton: true,
            autoClose: true,
            closeOnClick: true,
            maxWidth: 320,
            minWidth: 240,
            autoPan: true
          });
          // bindPopup() above already gives click-to-open for free (Leaflet's
          // default marker behavior) — nothing else needed here.
        }
      });
    }

    var layers = {};
    var currentView = 'all';

    function showView(view) {
      currentView = view;
      updateDashboard(view);
      if (!layers.blue) return;
      [layers.redAll, layers.redOnly, layers.blue].forEach(function (lyr) { map.removeLayer(lyr); });
      if (view === 'all')           { layers.redOnly.addTo(map); layers.blue.addTo(map); }
      if (view === 'registered')    { layers.redAll.addTo(map); }
      if (view === 'participating') { layers.blue.addTo(map); }
      var btns = document.querySelectorAll('.cbr-toggle button');
      for (var i = 0; i < btns.length; i++) {
        btns[i].classList.toggle('active', btns[i].getAttribute('data-view') === view);
      }
    }

    var toggle = L.control({position: 'topleft'});
    toggle.onAdd = function (map) {
      var div = L.DomUtil.create('div', 'cbr-toggle');
      div.innerHTML =
        '<button data-view=\"all\" class=\"active\"><span class=\"dot red\"></span><span class=\"dot blue\"></span>All</button>' +
        '<button data-view=\"registered\"><span class=\"dot red\"></span>Registered</button>' +
        '<button data-view=\"participating\"><span class=\"dot blue\"></span>Participating</button>';
      L.DomEvent.disableClickPropagation(div);
      L.DomEvent.on(div, 'click', function (e) {
        var btn = e.target.closest('button');
        if (btn) showView(btn.getAttribute('data-view'));
      });
      return div;
    };
    toggle.addTo(map);

    Promise.all([
      fetch(baseUrl + 'campuses.json').then(r => r.json()),
      // Fall back to no blue markers if participating.json is missing
      fetch(baseUrl + 'participating.json').then(r => r.json()).catch(() => ({ type: 'FeatureCollection', features: [] }))
    ]).then(function (res) {
      var campuses = res[0], participating = res[1];
      layers.redAll  = makeLayer(campuses, markerIcon);
      layers.redOnly = makeLayer(campuses, markerIcon, function (f) { return !f.properties.participating; });
      layers.blue    = makeLayer(participating, markerBlueIcon);
      viewCounts = {
        all:           countView(campuses.features),
        registered:    countView(campuses.features.filter(function (f) { return !f.properties.participating; })),
        participating: countView(participating.features)
      };
      showView(currentView);
    });
  }
"

# --- STEP 3: BUILD MAP ---
map_shell <- leaflet(options = leafletOptions(
  minZoom = 4, maxZoom = 15, zoomControl = FALSE, dragging = TRUE, tap = TRUE, touchZoom = TRUE
)) %>%
  setView(lng = 78.9629, lat = 22.5937, zoom = 5) %>%
  addTiles(urlTemplate = "https://mt1.google.com/vt/lyrs=m&x={x}&y={y}&z={z}&apistyle=s.t:2|s.e:g|p.v:off") %>%
  addPolygons(data = in_simple, fill = FALSE, color = "#333333", weight = 1.5, opacity = 1.0, options = pathOptions(interactive = FALSE)) %>%
  prependContent(tags$head(
    tags$meta(name="viewport", content="width=device-width, initial-scale=1.0, maximum-scale=1.0, user-scalable=no"),
    
    # --- SOCIAL MEDIA / LINK PREVIEW TAGS ---
    tags$meta(property="og:title", content="Campus Biodiversity Register"),
    tags$meta(property="og:description", content="Explore registered campuses and events for the Campus Biodiversity Register."),
    tags$meta(property="og:url", content="https://birdcountindia.github.io/cbr-map/"),
    tags$meta(property="og:type", content="website"),
    
    tags$style(HTML("
      body, html, #htmlwidget_container, .leaflet { width: 100%; height: 100%; margin: 0; padding: 0; overflow: hidden; }

      /* ---------- FLASHY-BUT-MINIMAL HOVER CARD ---------- */
      /* Strip Leaflet's default bubble so the card floats cleanly */
      .cbr-hover-popup .leaflet-popup-content-wrapper { background: transparent; box-shadow: none; padding: 0; border-radius: 18px; }
      .cbr-hover-popup .leaflet-popup-content { margin: 0; }
      .cbr-hover-popup .leaflet-popup-tip-container { display: none; }
      .cbr-hover-popup .leaflet-popup-close-button { color: #b0b8c0; z-index: 5; padding: 6px 8px 0 0; }
      .cbr-hover-popup .leaflet-popup-close-button:hover { color: #e74c3c; }

      .cbr-hover-card {
        font-family: 'Helvetica Neue', Helvetica, Arial, sans-serif;
        min-width: 220px; max-width: 300px;
        background: #ffffff;
        border-radius: 18px;
        padding: 16px 18px;
        border: 1px solid rgba(0,0,0,0.06);
        box-shadow: 0 12px 34px rgba(0,0,0,0.20);
        white-space: normal;
      }
      .cbr-title { text-align: center; font-size: 18px; font-weight: 800; text-transform: capitalize; color: #1f2d3d; margin: 0 0 2px; line-height: 1.25; word-wrap: break-word; }
      .cbr-title a { color: #1f2d3d; text-decoration: none; }
      .cbr-title a:hover { color: #e74c3c; }
      .cbr-sub { text-align: center; font-size: 12px; color: #7a8794; text-transform: capitalize; margin-bottom: 2px; }
      .cbr-divider { height: 1px; background: linear-gradient(to right, transparent, #e6e9ec, transparent); margin: 12px 0; }
      .cbr-coord-wrap { display: flex; flex-direction: column; gap: 10px; }
      .cbr-coord { display: flex; align-items: center; justify-content: space-between; gap: 8px; }
      .cbr-coord-name { font-size: 13px; font-weight: 600; color: #2c3e50; }
      .cbr-coord-links { display: flex; gap: 6px; flex-shrink: 0; }
      .cbr-chip { display: inline-flex; align-items: center; justify-content: center; height: 28px; min-width: 28px; padding: 0 9px; border-radius: 9px; font-size: 13px; font-weight: 700; text-decoration: none; background: #f1f3f5; color: #495057; transition: transform .12s ease, background .12s ease; }
      .cbr-chip:hover { transform: translateY(-1px); }
      .cbr-pills { display: flex; flex-wrap: wrap; gap: 8px; justify-content: center; }
      .cbr-pill { flex: 1 1 auto; text-align: center; padding: 9px 14px; border-radius: 10px; font-size: 12px; font-weight: 700; text-decoration: none; background: #fff; color: #e74c3c; border: 1.5px solid #e74c3c; transition: all .12s ease; white-space: nowrap; }
      .cbr-pill:hover { background: #e74c3c; color: #fff; }
      /* --------------------------------------------------- */

      /* ---------- VIEW TOGGLE (top centre) ---------- */
      .leaflet-top.leaflet-left .cbr-toggle {
        position: fixed; top: 10px; left: 50%; transform: translateX(-50%); margin: 0 !important;
        display: flex; background: rgba(255,255,255,0.95); border-radius: 22px; padding: 4px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.2); font-family: 'Helvetica Neue', Arial, sans-serif;
      }
      .cbr-toggle button {
        display: inline-flex; align-items: center; gap: 4px; border: none; background: transparent; cursor: pointer;
        padding: 7px 14px; border-radius: 18px; font-size: 13px; font-weight: 700; color: #495057; white-space: nowrap;
      }
      .cbr-toggle button.active { background: #1f2d3d; color: #fff; }
      .cbr-toggle .dot { width: 9px; height: 9px; border-radius: 50%; display: inline-block; }
      .cbr-toggle .dot.red { background: #e74c3c; }
      .cbr-toggle .dot.blue { background: #2f80ed; }
      .cbr-toggle .dot + .dot { margin-left: -2px; }
      .cbr-toggle .dot:last-of-type { margin-right: 2px; }

      #bci-logo { position: absolute; bottom: 12px; right: 12px; z-index: 1000; }
      #bci-logo img { height: 65px; width: auto; opacity: 1.0; border-radius: 12px; box-shadow: 0 4px 10px rgba(0,0,0,0.1); }
      .stats-dashboard { background: rgba(255, 255, 255, 0.95); padding: 8px 12px; border-radius: 8px; box-shadow: 0 2px 10px rgba(0,0,0,0.2); font-family: 'Helvetica Neue', Arial, sans-serif; min-width: 110px; margin-top: 10px !important; }
      .stat-item { margin-bottom: 8px; text-align: center; border-bottom: 1px solid #eee; padding-bottom: 4px; }
      .stat-item:last-child { border-bottom: none; margin-bottom: 0; }
      .stat-label { font-size: 10px; text-transform: uppercase; letter-spacing: 0.5px; color: #666; margin-top: -2px; }
      .stat-value { font-size: 26px; font-weight: 800; color: #1b5e20; line-height: 1.0; transition: color .15s ease; }
      .stat-updated { font-size: 9px; color: #888; text-align: center; margin-top: 4px; line-height: 1.3; white-space: nowrap; }
      .stat-updated:empty { display: none; }
      @media (max-width: 600px) {
        /* Stats box + filters side by side, filters stacked vertically */
        .leaflet-top.leaflet-left { display: flex; flex-direction: row; align-items: flex-start; }
        .leaflet-top.leaflet-left .leaflet-control { clear: none; }
        .stats-dashboard { padding: 6px 10px; min-width: 88px; }
        .stat-value { font-size: 20px; }
        .stat-label { font-size: 9px; }
        .leaflet-top.leaflet-left .cbr-toggle {
          position: relative; top: 0; left: 0; transform: none; margin: 10px 0 0 8px !important;
          flex-direction: column; align-items: stretch; border-radius: 12px; gap: 2px;
        }
        .cbr-toggle button { padding: 6px 10px; font-size: 11px; border-radius: 9px; }
        #bci-logo img { height: 48px; } #bci-logo { bottom: 10px; right: 10px; }
        .cbr-hover-card { min-width: 200px; max-width: 280px; }
      }
    "))
  )) %>%
  appendContent(tags$div(id = "bci-logo", tags$img(src = "icons/logos.png"))) %>%
  onRender(js_logic, data = map_data_bundle)

# --- STEP 4: SAVE ---
saveWidget(map_shell, file = "index.html", selfcontained = TRUE)