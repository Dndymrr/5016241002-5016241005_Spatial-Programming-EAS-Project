library(terra); library(sf); library(dplyr)
library(leaflet); library(htmlwidgets); library(htmltools); library(jsonlite)

terraOptions(todisk = TRUE, memfrac = 0.5)

# ---- pengaturan ------------------------------------------------------
out <- "C:/Users/ASUS/Downloads/PEMSPA PROJECT/KAB. MOJOKERTO/"

BATAS_MB         <- 5                          # batas total ukuran output
FAKTOR           <- c(6, 8, 10, 12, 16, 20)    # faktor perkecil raster (x 10 m), dicoba berurutan
GABUNG_SATU_FILE <- FALSE                      # TRUE = coba satu file HTML (butuh pandoc + internet)
SIMPLIFIKASI_M   <- 30                         # penyederhanaan batas kecamatan (meter)
judul_web        <- "Mojokerto Regency WebGIS"


# ==== 1. DATA KECAMATAN + STATISTIK ==================================

kec <- st_read(paste0(out, "kec_mojokerto_utm49s.gpkg"))
kec <- st_simplify(kec, dTolerance = SIMPLIFIKASI_M, preserveTopology = TRUE)
kec <- st_transform(kec, 4326)

tabel <- read.csv(paste0(out, "zonal_stat_kecamatan.csv"))
kec   <- left_join(kec, tabel, by = c("KECAMATAN" = "Kecamatan"))
kec$nama <- tools::toTitleCase(tolower(kec$KECAMATAN))

idx_nama <- c("NDVI", "NDBI", "NDWI", "NDCI")

bikin_popup <- function(i) {
  r <- st_drop_geometry(kec)[i, ]
  baris <- sapply(idx_nama, function(n) {
    sprintf("<tr><td>%s</td><td>%.3f</td><td>%.3f</td><td>%.3f</td><td>%.3f</td><td>%.3f</td></tr>",
            n, r[[paste0(n, "_mean")]], r[[paste0(n, "_min")]], r[[paste0(n, "_max")]],
            r[[paste0(n, "_median")]], r[[paste0(n, "_sd")]])
  })
  paste0('<div class="pop"><div class="pop-h">', r$nama, ' District</div>',
         '<table><tr><th>Index</th><th>Mean</th><th>Min</th><th>Max</th>',
         '<th>Median</th><th>Std</th></tr>',
         paste(baris, collapse = ""), "</table></div>")
}
popups <- sapply(seq_len(nrow(kec)), bikin_popup)

labels <- lapply(
  sprintf("<b>%s</b><br>Mean NDVI: %.3f", kec$nama, kec$NDVI_mean), HTML)


# ==== 2. RASTER ======================================================

k0 <- rast(paste0(out, "klasifikasi_mojokerto.tif"))

# raster dasar 20 m (dihitung sekali; nanti diperkecil lagi sesuai ukuran)
klas_b <- aggregate(k0, 2, fun = "modal", na.rm = TRUE)
muat_b <- function(f) aggregate(rast(paste0(out, f)), 2, fun = "mean", na.rm = TRUE)
ndvi_b <- muat_b("NDVI_mojokerto.tif")
ndwi_b <- muat_b("NDWI_mojokerto.tif")
ndbi_b <- muat_b("NDBI_mojokerto.tif")
ndci_b <- muat_b("NDCI_mojokerto.tif")

# komposisi kelas dari raster asli 10 m
f <- freq(k0)
f$persen <- 100 * f$count / sum(f$count)
f$km2    <- f$count * 100 / 1e6

warna    <- c("#2E8B3E", "#D62728", "#1F77B4", "#C8C8C8")
nama_k   <- c("Vegetation", "Buildings", "Water", "Clouds")

pal_k    <- colorFactor(warna, domain = 1:4, na.color = "transparent")
pal_ndvi <- colorNumeric("YlGn",   c(-0.5, 1),   na.color = "transparent")
pal_ndwi <- colorNumeric("YlGnBu", c(-1, 0.6),   na.color = "transparent")
pal_ndbi <- colorNumeric("OrRd",   c(-0.7, 0.7), na.color = "transparent")
pal_ndci <- colorNumeric("BuPu",   c(-0.5, 0.9), na.color = "transparent")
pal_kec  <- colorNumeric("YlGn",   domain = kec$NDVI_mean)


# ==== 2b. DATA DASBOR (dari data asli 10 m; disimpan di cache) ========

cache <- paste0(out, "dashboard_data.rds")

if (file.exists(cache)) {
  dat <- readRDS(cache)
  message("Data dasbor dibaca dari cache: ", cache,
          "  (hapus file ini kalau analisis diubah)")
} else {
  message("Menghitung data dasbor (beberapa menit)...")

  # (a) luas tiap kelas per kecamatan
  kecv <- vect(paste0(out, "kec_mojokerto_utm49s.gpkg"))
  kecv$id <- seq_len(nrow(kecv))
  stopifnot(identical(kec$KECAMATAN, kecv$KECAMATAN))

  z  <- rasterize(kecv, k0, field = "id")
  ct <- as.data.frame(crosstab(c(z, k0), long = TRUE))
  names(ct) <- c("zone", "class", "n")
  ct$zone  <- factor(ct$zone,  levels = seq_len(nrow(kecv)))
  ct$class <- factor(ct$class, levels = 1:4)
  tab <- xtabs(n ~ zone + class, data = ct)

  # (b) nilai indeks di dalam tiap kelas (sampel acak 1 juta piksel)
  idx <- rast(paste0(out, c("NDVI", "NDWI", "NDBI", "NDCI"), "_mojokerto.tif"))
  names(idx) <- c("NDVI", "NDWI", "NDBI", "NDCI")
  s <- c(idx, k0)
  names(s)[5] <- "CLASS"
  set.seed(1)
  d <- spatSample(s, size = 1000000, method = "random", na.rm = TRUE, as.df = TRUE)

  ringkas <- function(v) {
    list(mean = mean(v), median = median(v),
         p05 = unname(quantile(v, 0.05)), p95 = unname(quantile(v, 0.95)), sd = sd(v))
  }
  stats_kelas <- lapply(1:4, function(k) {
    dk <- d[d$CLASS == k, ]
    setNames(lapply(idx_nama, function(n) ringkas(dk[[n]])), idx_nama)
  })

  aturan <- c("Base class: valid pixels not assigned to another class",
              "NDBI &gt; 0.05 and NDVI &lt; 0.45",
              "NDWI &gt; 0.05",
              "NDWI &gt; -0.15 and NDCI &lt; 0.08")
  catatan <- c(
    "Also absorbs cloud shadow and some bare land, because only four classes are mapped.",
    "Mostly bare land: about 97% of these pixels are non-vegetated land in the Sentinel-2 scene classification. Harvested fields in the dry season resemble built-up areas.",
    "Rivers are captured; some pixels at cloud edges are misclassified as water.",
    "Threshold-based cloud (6.63%) is lower than cloud in the scene classification band (9.32%); thin clouds are missed.")

  batas <- lapply(seq_len(nrow(kec)), function(i) {
    b <- st_bbox(kec[i, ])
    c(b[["ymin"]], b[["xmin"]], b[["ymax"]], b[["xmax"]])
  })

  dat <- list(
    total  = sum(f$km2),
    pixels = sum(f$count),
    classes = lapply(1:4, function(i) list(
      id = i, name = nama_k[i], color = warna[i],
      rule = aturan[i], note = catatan[i],
      pixels = f$count[f$value == i],
      area   = f$km2[f$value == i],
      share  = f$persen[f$value == i])),
    districts = lapply(seq_len(nrow(kec)), function(i) list(
      name   = kec$nama[i],
      total  = sum(tab[i, ]) * 100 / 1e6,
      km2    = as.numeric(tab[i, ]) * 100 / 1e6,
      bounds = batas[[i]])),
    stats = stats_kelas
  )
  saveRDS(dat, cache)
}

json    <- toJSON(dat, auto_unbox = TRUE, digits = 5, na = "null")
data_js <- paste0("window.WEBGIS_DATA = ", json, ";")


# ==== 3. PANEL HTML ===================================================

title_html <- HTML(paste0(
  '<div class="t1">Mojokerto Regency</div>',
  '<div class="t2">Land cover &amp; spectral index explorer</div>',
  '<div class="t3">Sentinel-2 L2A &middot; 14 September 2026 &middot; 10 m</div>'))

baris_k <- sapply(1:4, function(i) {
  p <- f$persen[f$value == i]; a <- f$km2[f$value == i]
  sprintf(paste0('<div class="cmp-row"><div class="cmp-top">',
                 '<span class="sw" style="background:%s"></span>',
                 '<span class="nm">%s</span>',
                 '<span class="val">%.1f%% &middot; %.1f km&sup2;</span></div>',
                 '<div class="bar"><i style="width:%.2f%%;background:%s"></i></div></div>'),
          warna[i], nama_k[i], p, a, p, warna[i])
})

comp_html <- HTML(paste0(
  '<div class="cmp-h">Land cover composition</div>',
  paste(baris_k, collapse = ""),
  sprintf('<div class="cmp-f">Total %.0f km&sup2; &middot; Click a district for statistics</div>',
          sum(f$km2))))


# ==== 4. TAMPILAN (CSS) ===============================================

css <- r"---(
.leaflet-container { font-family: "Segoe UI", Roboto, Helvetica, Arial, sans-serif; background: #dfe6ea; }
.leaflet-left { transition: left .28s ease; }

.title-ctl { position: fixed; top: 14px; left: 50%; transform: translateX(-50%);
  background: linear-gradient(135deg, rgba(16,42,67,.93), rgba(31,111,67,.90));
  color: #fff; padding: 10px 26px; border-radius: 14px; text-align: center;
  box-shadow: 0 8px 28px rgba(0,0,0,.28); border: none !important; margin: 0 !important;
  transition: left .28s ease; }
.title-ctl .t1 { font-size: 21px; font-weight: 700; letter-spacing: .3px; }
.title-ctl .t2 { font-size: 12.5px; opacity: .9; margin-top: 1px; }
.title-ctl .t3 { font-size: 11px; opacity: .68; margin-top: 4px; }

.cmp-ctl { background: rgba(255,255,255,.95); border-radius: 14px; padding: 12px 15px;
  width: 270px; box-shadow: 0 6px 22px rgba(0,0,0,.22); color: #1b2a3a; border: none !important; }
.cmp-h { font-size: 13px; font-weight: 700; margin-bottom: 8px; letter-spacing: .2px; }
.cmp-row { margin-bottom: 7px; }
.cmp-top { display: flex; align-items: center; font-size: 12px; }
.cmp-top .sw { width: 11px; height: 11px; border-radius: 3px; margin-right: 7px; flex: none; }
.cmp-top .nm { font-weight: 600; flex: 1; }
.cmp-top .val { color: #556; font-variant-numeric: tabular-nums; }
.bar { height: 6px; background: #e8edf0; border-radius: 4px; margin-top: 3px; overflow: hidden; }
.bar i { display: block; height: 100%; border-radius: 4px; }
.cmp-f { font-size: 10.5px; color: #778; margin-top: 8px; border-top: 1px solid #e6ebee; padding-top: 6px; }

.leaflet-control-layers { border-radius: 14px !important; border: none !important;
  box-shadow: 0 6px 22px rgba(0,0,0,.22) !important; padding: 6px 10px; font-size: 13px; color: #1b2a3a; }
.info.legend { background: rgba(255,255,255,.95) !important; border-radius: 12px; padding: 10px 12px;
  box-shadow: 0 6px 20px rgba(0,0,0,.2); color: #1b2a3a; font-size: 12px; border: none; }
.opacity-ctl { background: rgba(255,255,255,.95); border-radius: 12px; padding: 8px 12px;
  box-shadow: 0 6px 20px rgba(0,0,0,.2); font-size: 12px; color: #1b2a3a; width: 150px; }
.opacity-ctl label { display: block; font-weight: 600; margin-bottom: 3px; }
.opacity-ctl input { width: 100%; }
.leaflet-bar { border-radius: 10px !important; box-shadow: 0 4px 14px rgba(0,0,0,.2) !important; border: none !important; }
.leaflet-bar a:first-child { border-radius: 10px 10px 0 0 !important; }
.leaflet-bar a:last-child { border-radius: 0 0 10px 10px !important; }

.leaflet-popup-content-wrapper { border-radius: 14px; padding: 0; overflow: hidden;
  box-shadow: 0 10px 30px rgba(0,0,0,.3); }
.leaflet-popup-content { margin: 0 !important; }
.leaflet-popup-close-button { color: #fff !important; }
.pop-h { background: linear-gradient(135deg, #1f6f43, #2e8b3e); color: #fff;
  padding: 11px 38px 11px 16px; font-weight: 700; font-size: 15px; }
.pop table { border-collapse: collapse; margin: 10px 14px 14px; font-size: 12px; }
.pop th { text-align: right; color: #667; font-weight: 600; padding: 3px 8px; }
.pop td { text-align: right; padding: 4px 8px; border-top: 1px solid #edf0f2; font-variant-numeric: tabular-nums; }
.pop td:first-child, .pop th:first-child { text-align: left; font-weight: 700; color: #1f6f43; }
.leaflet-tooltip { border-radius: 8px; border: none; box-shadow: 0 4px 14px rgba(0,0,0,.25);
  font-size: 12px; color: #1b2a3a; }

/* ---------- dasbor ---------- */
body.dash-open .leaflet-left { left: min(520px, 94vw); }
body.dash-open .title-ctl { left: calc(50% + min(520px, 94vw) / 2); }

.dash-btn { background: #1f6f43; border-radius: 22px; box-shadow: 0 4px 14px rgba(0,0,0,.28); margin-top: 8px !important; }
.dash-btn a { display: block; padding: 7px 16px; color: #fff !important; font-weight: 700;
  font-size: 13px; text-decoration: none; line-height: 1.3; }
.dash-btn:hover { background: #17573a; }

#dash { position: fixed; top: 0; left: 0; bottom: 0; width: 520px; max-width: 94vw;
  background: #f3f6f8; z-index: 1100; transform: translateX(-103%); transition: transform .28s ease;
  box-shadow: 8px 0 30px rgba(0,0,0,.28); display: flex; flex-direction: column; color: #1b2a3a;
  font-family: "Segoe UI", Roboto, Helvetica, Arial, sans-serif; }
#dash.open { transform: translateX(0); }
.dash-head { background: linear-gradient(135deg, #102a43, #1f6f43); color: #fff; padding: 14px 18px;
  display: flex; justify-content: space-between; align-items: center; }
.dash-t { font-size: 18px; font-weight: 700; }
.dash-s { font-size: 12px; opacity: .8; margin-top: 1px; }
#dash-x { background: none; border: none; color: #fff; font-size: 30px; cursor: pointer; line-height: 1; padding: 0 4px; }
.dash-tabs { display: flex; gap: 6px; padding: 10px 12px; overflow-x: auto; background: #fff;
  border-bottom: 1px solid #e3e8ec; }
.dash-tab { border: none; background: #eef2f5; color: #35495e; padding: 7px 13px; border-radius: 20px;
  font-size: 12.5px; font-weight: 600; cursor: pointer; white-space: nowrap; }
.dash-tab:hover { background: #e0e8ed; }
.dash-tab.on { background: #1f6f43; color: #fff; }
.dash-body { flex: 1; overflow-y: auto; padding: 14px 16px 32px; }
.kpis { display: grid; grid-template-columns: repeat(3, 1fr); gap: 10px; margin-bottom: 14px; }
.kpi { background: #fff; border-radius: 12px; padding: 10px 12px; box-shadow: 0 2px 8px rgba(0,0,0,.06); }
.kpi b { display: block; font-size: 17px; line-height: 1.25; }
.kpi span { font-size: 11px; color: #778; }
.card { background: #fff; border-radius: 12px; padding: 12px 14px; margin-bottom: 14px;
  box-shadow: 0 2px 8px rgba(0,0,0,.06); }
.card h4 { margin: 0 0 10px; font-size: 13px; }
.cls-head { border-radius: 12px; padding: 12px 14px; margin-bottom: 14px; }
.ch-t { font-size: 18px; font-weight: 700; }
.ch-r { font-size: 12px; margin-top: 3px; font-weight: 600; opacity: .95; }
.ch-n { font-size: 11.5px; margin-top: 5px; opacity: .92; line-height: 1.35; }
.note { font-size: 10.5px; color: #778; margin-top: 6px; }
.nochart { font-size: 12px; color: #a33; padding: 10px; background: #fdf1f1; border-radius: 8px; }
table.dt { width: 100%; border-collapse: collapse; font-size: 12px; }
table.dt th { text-align: right; color: #667; font-weight: 600; padding: 4px 6px;
  border-bottom: 2px solid #e6ebee; font-size: 11.5px; }
table.dt td { text-align: right; padding: 5px 6px; border-top: 1px solid #eef1f3;
  font-variant-numeric: tabular-nums; vertical-align: top; }
table.dt .l { text-align: left; }
table.dt tr.tot td { font-weight: 700; border-top: 2px solid #cfd8dc; background: #f4f7f9; }
table.dt tr.click { cursor: pointer; }
table.dt tr.click:hover td { background: #eaf5ee; }
.pct { display: block; font-size: 10.5px; color: #778; }
.dot { display: inline-block; width: 9px; height: 9px; border-radius: 50%; margin-right: 5px; }

/* ---------- layar sempit (mis. panel Viewer RStudio) ---------- */
@media (max-width: 760px) {
  .title-ctl { padding: 6px 12px; top: 8px; }
  .title-ctl .t1 { font-size: 15px; }
  .title-ctl .t2 { font-size: 10.5px; }
  .title-ctl .t3 { display: none; }
  .cmp-ctl { width: 205px; padding: 8px 10px; }
  .cmp-f { display: none; }
  .opacity-ctl { display: none; }
  .leaflet-control-layers { font-size: 11.5px; padding: 4px 8px; }
  .info.legend { padding: 6px 8px; font-size: 11px; }
  .kpis { grid-template-columns: repeat(2, 1fr); }
  .dash-btn a { padding: 6px 12px; font-size: 12px; }
  body.dash-open .leaflet-left { left: 0; visibility: hidden; }
  body.dash-open .title-ctl { display: none; }
}
)---"


# ==== 5. JAVASCRIPT ===================================================

# 5a. satu raster sekaligus + slider transparansi
js <- r"---(
function(el, x) {
  var map = this;
  var rasters = ["Land cover", "NDVI", "NDWI", "NDBI", "NDCI"];

  map.on("overlayadd", function(e) {
    if (rasters.indexOf(e.name) > -1) {
      rasters.forEach(function(n) {
        if (n !== e.name) {
          var g = map.layerManager.getLayerGroup(n, false);
          if (g && map.hasLayer(g)) { map.removeLayer(g); }
        }
      });
    }
  });

  try {
    var ctl = L.control({position: "topright"});
    ctl.onAdd = function() {
      var div = L.DomUtil.create("div", "opacity-ctl");
      div.innerHTML = "<label>Raster opacity</label><input type='range' min='0.1' max='1' step='0.05' value='0.85'>";
      L.DomEvent.disableClickPropagation(div);
      div.querySelector("input").addEventListener("input", function() {
        var v = parseFloat(this.value);
        rasters.forEach(function(n) {
          var g = map.layerManager.getLayerGroup(n, false);
          if (g) { g.eachLayer(function(l) { if (l.setOpacity) { l.setOpacity(v); } }); }
        });
      });
      return div;
    };
    ctl.addTo(map);
  } catch (err) { console.log(err); }
}
)---"

# 5b. dasbor grafik dan tabel
js_dash <- r"---(
function(el, x) {
  var map = this;
  var D = window.WEBGIS_DATA;
  if (!D) { console.log("WEBGIS_DATA missing"); return; }

  var hasChart = (typeof Chart !== "undefined");
  if (hasChart) {
    Chart.defaults.font.family = '"Segoe UI", Roboto, Helvetica, Arial, sans-serif';
    Chart.defaults.font.size = 11;
    Chart.defaults.color = "#35495e";
  }
  var charts = [];
  var IDX = ["NDVI", "NDBI", "NDWI", "NDCI"];
  var rendered = false;
  var shifted = false;

  function narrow() { return window.innerWidth <= 760; }
  function dashW() { return Math.min(520, window.innerWidth * 0.94); }
  function f(v, d) {
    return Number(v).toLocaleString("en-US", {minimumFractionDigits: d, maximumFractionDigits: d});
  }
  function killCharts() { charts.forEach(function(c) { c.destroy(); }); charts = []; }
  function kpi(label, value) { return '<div class="kpi"><b>' + value + '</b><span>' + label + '</span></div>'; }
  function card(title, inner) { return '<div class="card"><h4>' + title + '</h4>' + inner + '</div>'; }
  function box(id, h) { return '<div style="position:relative;height:' + h + 'px"><canvas id="' + id + '"></canvas></div>'; }
  function noChart() { return '<div class="nochart">Charts could not be loaded (internet connection needed). The tables remain available.</div>'; }

  // ---------- kerangka dasbor ----------
  var dash = document.createElement("div");
  dash.id = "dash";
  dash.innerHTML =
    '<div class="dash-head"><div><div class="dash-t">Charts &amp; tables</div>' +
    '<div class="dash-s">Land cover classification &middot; Mojokerto Regency</div></div>' +
    '<button id="dash-x" title="Close">&times;</button></div>' +
    '<div class="dash-tabs" id="dash-tabs"></div><div class="dash-body" id="dash-body"></div>';
  document.body.appendChild(dash);
  var tabsEl = dash.querySelector("#dash-tabs");
  var bodyEl = dash.querySelector("#dash-body");

  function zoomTo(i) {
    var b = D.districts[i].bounds;
    if (narrow()) { toggle(false); }
    var open = dash.classList.contains("open");
    map.fitBounds([[b[0], b[1]], [b[2], b[3]]],
      {paddingTopLeft: [open ? dashW() + 30 : 30, 90], paddingBottomRight: [30, 30]});
  }

  // ---------- Overview ----------
  function overview(body) {
    var tot = D.total;
    var html = '<div class="kpis">' + kpi("Total area", f(tot, 0) + " km&sup2;") +
               kpi("Districts", D.districts.length) + kpi("Pixels (10 m)", f(D.pixels, 0)) + '</div>';
    html += card("Land cover share", hasChart ? box("c-donut", 230) : noChart());
    html += card("Mean spectral index by class",
                 (hasChart ? box("c-idx", 240) : "") +
                 '<div class="note">Mean of a random sample of 1,000,000 pixels.</div>');
    var rows = D.classes.map(function(c) {
      return '<tr><td class="l"><span class="dot" style="background:' + c.color + '"></span>' + c.name +
             '</td><td>' + f(c.area, 2) + '</td><td>' + f(c.share, 2) + '%</td><td class="l">' + c.rule + '</td></tr>';
    }).join("");
    html += card("Classification summary",
      '<table class="dt"><tr><th class="l">Class</th><th>Area (km&sup2;)</th><th>Share</th><th class="l">Rule</th></tr>' +
      rows + '<tr class="tot"><td class="l">Total</td><td>' + f(tot, 2) + '</td><td>100.00%</td><td></td></tr></table>');
    body.innerHTML = html;
    if (!hasChart) { return; }

    charts.push(new Chart(document.getElementById("c-donut"), {
      type: "doughnut",
      data: {labels: D.classes.map(function(c) { return c.name; }),
             datasets: [{data: D.classes.map(function(c) { return c.area; }),
                         backgroundColor: D.classes.map(function(c) { return c.color; }),
                         borderWidth: 2, borderColor: "#fff"}]},
      options: {maintainAspectRatio: false, cutout: "58%",
        plugins: {legend: {position: "right"},
          tooltip: {callbacks: {label: function(ctx) {
            var c = D.classes[ctx.dataIndex];
            return " " + f(c.area, 2) + " km2 (" + f(c.share, 2) + "%)"; }}}}}
    }));
    charts.push(new Chart(document.getElementById("c-idx"), {
      type: "bar",
      data: {labels: IDX,
        datasets: D.classes.map(function(c) {
          return {label: c.name, backgroundColor: c.color, borderRadius: 3,
                  data: IDX.map(function(n) { return D.stats[c.id - 1][n].mean; })};
        })},
      options: {maintainAspectRatio: false, plugins: {legend: {position: "bottom"}},
                scales: {y: {title: {display: true, text: "Mean index value"}}}}
    }));
  }

  // ---------- Tab satu kelas ----------
  function classTab(body, k) {
    var c = D.classes[k];
    var rows = D.districts.map(function(d, i) { return {i: i, name: d.name, a: d.km2[k], tot: d.total}; })
                          .sort(function(p, q) { return q.a - p.a; });
    var top = rows.slice().sort(function(p, q) { return q.a / q.tot - p.a / p.tot; })[0];
    var txt = (c.id === 4) ? "#1b2a3a" : "#fff";

    var html = '<div class="cls-head" style="background:' + c.color + ';color:' + txt + '">' +
               '<div class="ch-t">' + c.name + '</div><div class="ch-r">Rule: ' + c.rule + '</div>' +
               '<div class="ch-n">' + c.note + '</div></div>';
    html += '<div class="kpis">' + kpi("Area", f(c.area, 2) + " km&sup2;") +
            kpi("Share of regency", f(c.share, 2) + "%") +
            kpi("Highest share", top.name + " (" + f(100 * top.a / top.tot, 1) + "%)") + '</div>';

    var bars = D.districts.map(function(d) { return {n: d.name, p: 100 * d.km2[k] / d.total}; })
                          .sort(function(p, q) { return q.p - p.p; });
    html += card("Share of each district covered by " + c.name.toLowerCase(),
                 hasChart ? box("c-bar", 26 * bars.length + 50) : noChart());

    var trs = rows.map(function(r) {
      return '<tr class="click" data-d="' + r.i + '"><td class="l">' + r.name + '</td><td>' + f(r.a, 2) +
             '</td><td>' + f(100 * r.a / r.tot, 1) + '%</td><td>' + f(100 * r.a / c.area, 1) + '%</td></tr>';
    }).join("");
    html += card("Area by district (click a row to zoom)",
      '<table class="dt"><tr><th class="l">District</th><th>Area (km&sup2;)</th><th>% of district</th><th>% of class</th></tr>' +
      trs + '<tr class="tot"><td class="l">Regency</td><td>' + f(c.area, 2) + '</td><td>' + f(c.share, 2) +
      '%</td><td>100.0%</td></tr></table>');

    var st = IDX.map(function(n) {
      var s = D.stats[k][n];
      return '<tr><td class="l">' + n + '</td><td>' + f(s.mean, 3) + '</td><td>' + f(s.median, 3) + '</td><td>' +
             f(s.p05, 3) + '</td><td>' + f(s.p95, 3) + '</td><td>' + f(s.sd, 3) + '</td></tr>';
    }).join("");
    html += card("Spectral index values within this class",
      '<table class="dt"><tr><th class="l">Index</th><th>Mean</th><th>Median</th><th>P5</th><th>P95</th><th>Std</th></tr>' +
      st + '</table><div class="note">From a random sample of 1,000,000 pixels. P5 and P95 are the 5th and 95th percentiles.</div>');
    body.innerHTML = html;
    if (!hasChart) { return; }

    charts.push(new Chart(document.getElementById("c-bar"), {
      type: "bar",
      data: {labels: bars.map(function(b) { return b.n; }),
             datasets: [{data: bars.map(function(b) { return b.p; }), backgroundColor: c.color, borderRadius: 4}]},
      options: {indexAxis: "y", maintainAspectRatio: false,
        plugins: {legend: {display: false},
          tooltip: {callbacks: {label: function(ctx) { return " " + f(ctx.parsed.x, 2) + "% of district"; }}}},
        scales: {x: {title: {display: true, text: "% of district area"}}}}
    }));
  }

  // ---------- Tab semua kecamatan ----------
  function districtsTab(body) {
    var ds = D.districts.map(function(d, i) { return {i: i, d: d}; })
                        .sort(function(p, q) { return q.d.total - p.d.total; });
    var html = card("Class composition by district (% of district area)",
                    hasChart ? box("c-stack", 26 * ds.length + 70) : noChart());

    var head = '<tr><th class="l">District</th><th>Total km&sup2;</th>' + D.classes.map(function(c) {
      return '<th><span class="dot" style="background:' + c.color + '"></span>' + c.name + '</th>'; }).join("") + '</tr>';
    var trs = ds.map(function(o) {
      var cells = o.d.km2.map(function(a) {
        return '<td>' + f(a, 1) + '<span class="pct">' + f(100 * a / o.d.total, 1) + '%</span></td>'; }).join("");
      return '<tr class="click" data-d="' + o.i + '"><td class="l">' + o.d.name + '</td><td>' + f(o.d.total, 1) + '</td>' + cells + '</tr>';
    }).join("");
    var tot = '<tr class="tot"><td class="l">Regency</td><td>' + f(D.total, 1) + '</td>' + D.classes.map(function(c) {
      return '<td>' + f(c.area, 1) + '<span class="pct">' + f(c.share, 1) + '%</span></td>'; }).join("") + '</tr>';
    html += card("Area by district and class, km&sup2; (click a row to zoom)",
                 '<table class="dt">' + head + trs + tot + '</table>');
    body.innerHTML = html;
    if (!hasChart) { return; }

    charts.push(new Chart(document.getElementById("c-stack"), {
      type: "bar",
      data: {labels: ds.map(function(o) { return o.d.name; }),
             datasets: D.classes.map(function(c, k) {
               return {label: c.name, backgroundColor: c.color,
                       data: ds.map(function(o) { return 100 * o.d.km2[k] / o.d.total; })};
             })},
      options: {indexAxis: "y", maintainAspectRatio: false,
        plugins: {legend: {position: "bottom"},
          tooltip: {callbacks: {label: function(ctx) { return " " + ctx.dataset.label + ": " + f(ctx.parsed.x, 1) + "%"; }}}},
        scales: {x: {stacked: true, max: 100, title: {display: true, text: "% of district area"}},
                 y: {stacked: true}}}
    }));
  }

  // ---------- tab dan navigasi ----------
  var tabs = [{id: "overview", label: "Overview", color: null}];
  D.classes.forEach(function(c, k) { tabs.push({id: "c" + k, label: c.name, color: c.color}); });
  tabs.push({id: "dist", label: "Districts", color: null});

  tabs.forEach(function(t) {
    var b = document.createElement("button");
    b.className = "dash-tab";
    b.dataset.id = t.id;
    b.innerHTML = (t.color ? '<span class="dot" style="background:' + t.color + '"></span>' : "") + t.label;
    b.addEventListener("click", function() { show(t.id); });
    tabsEl.appendChild(b);
  });

  function show(id) {
    killCharts();
    tabsEl.querySelectorAll(".dash-tab").forEach(function(t) { t.classList.toggle("on", t.dataset.id === id); });
    if (id === "overview") { overview(bodyEl); }
    else if (id === "dist") { districtsTab(bodyEl); }
    else { classTab(bodyEl, parseInt(id.slice(1), 10)); }
    bodyEl.scrollTop = 0;
    bodyEl.querySelectorAll("tr[data-d]").forEach(function(tr) {
      tr.addEventListener("click", function() { zoomTo(parseInt(tr.dataset.d, 10)); });
    });
  }

  function toggle(force) {
    var open = (force === undefined) ? !dash.classList.contains("open") : force;
    if (open === dash.classList.contains("open")) { return; }
    dash.classList.toggle("open", open);
    document.body.classList.toggle("dash-open", open);
    if (open && !narrow()) { map.panBy([-dashW() / 2, 0]); shifted = true; }
    if (!open && shifted) { map.panBy([dashW() / 2, 0]); shifted = false; }
    if (open && !rendered) { show("overview"); rendered = true; }
    setTimeout(function() { charts.forEach(function(c) { c.resize(); }); }, 330);
  }

  dash.querySelector("#dash-x").addEventListener("click", function() { toggle(false); });
  document.addEventListener("keydown", function(e) { if (e.key === "Escape") { toggle(false); } });

  var btn = L.control({position: "topleft"});
  btn.onAdd = function() {
    var div = L.DomUtil.create("div", "dash-btn");
    div.innerHTML = '<a href="#" role="button" title="Charts and tables for every class">&#128202; Charts &amp; tables</a>';
    L.DomEvent.disableClickPropagation(div);
    div.querySelector("a").addEventListener("click", function(e) { e.preventDefault(); toggle(); });
    return div;
  };
  btn.addTo(map);
}
)---"


# ==== 6. PETA (fungsi, agar ukuran bisa disesuaikan) ==================

bb <- st_bbox(kec)

bangun_peta <- function(fk) {
  g    <- fk %/% 2     # raster dasar sudah 20 m
  klas <- aggregate(klas_b, g, fun = "modal", na.rm = TRUE)
  ndvi <- aggregate(ndvi_b, g, fun = "mean",  na.rm = TRUE)
  ndwi <- aggregate(ndwi_b, g, fun = "mean",  na.rm = TRUE)
  ndbi <- aggregate(ndbi_b, g, fun = "mean",  na.rm = TRUE)
  ndci <- aggregate(ndci_b, g, fun = "mean",  na.rm = TRUE)

  m <- leaflet(options = leafletOptions(minZoom = 8)) |>
    fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]) |>

    addProviderTiles("Esri.WorldGrayCanvas", group = "Light") |>
    addProviderTiles("Esri.WorldImagery",    group = "Satellite") |>
    addProviderTiles("Esri.WorldTopoMap",    group = "Topographic") |>

    addRasterImage(klas, colors = pal_k,    opacity = 0.85, method = "ngb", group = "Land cover") |>
    addRasterImage(ndvi, colors = pal_ndvi, opacity = 0.85, group = "NDVI") |>
    addRasterImage(ndwi, colors = pal_ndwi, opacity = 0.85, group = "NDWI") |>
    addRasterImage(ndbi, colors = pal_ndbi, opacity = 0.85, group = "NDBI") |>
    addRasterImage(ndci, colors = pal_ndci, opacity = 0.85, group = "NDCI") |>

    addPolygons(data = kec, stroke = FALSE, fillColor = ~pal_kec(NDVI_mean),
                fillOpacity = 0.75, group = "District mean NDVI") |>

    addPolygons(data = kec, color = "#1b2a3a", weight = 1.2, opacity = 0.9,
                fillColor = "#ffffff", fillOpacity = 0,
                popup = popups, label = labels,
                popupOptions = popupOptions(maxWidth = 420, minWidth = 300),
                labelOptions = labelOptions(sticky = TRUE),
                highlightOptions = highlightOptions(weight = 3, color = "#ffb703",
                                                    fillColor = "#ffb703", fillOpacity = 0.15,
                                                    bringToFront = TRUE),
                group = "Districts") |>

    addLegend(position = "bottomright", pal = pal_ndvi, values = c(-0.5, 1),
              title = "NDVI", group = "NDVI", opacity = 1) |>
    addLegend(position = "bottomright", pal = pal_ndwi, values = c(-1, 0.6),
              title = "NDWI", group = "NDWI", opacity = 1) |>
    addLegend(position = "bottomright", pal = pal_ndbi, values = c(-0.7, 0.7),
              title = "NDBI", group = "NDBI", opacity = 1) |>
    addLegend(position = "bottomright", pal = pal_ndci, values = c(-0.5, 0.9),
              title = "NDCI", group = "NDCI", opacity = 1) |>
    addLegend(position = "bottomright", pal = pal_kec, values = kec$NDVI_mean,
              title = "Mean NDVI<br>by district", group = "District mean NDVI", opacity = 1) |>

    addControl(title_html, position = "topleft",   className = "title-ctl") |>
    addControl(comp_html,  position = "bottomleft", className = "cmp-ctl") |>
    addScaleBar(position = "bottomleft", options = scaleBarOptions(imperial = FALSE, maxWidth = 120)) |>

    addLayersControl(
      baseGroups    = c("Light", "Satellite", "Topographic"),
      overlayGroups = c("Land cover", "NDVI", "NDWI", "NDBI", "NDCI",
                        "District mean NDVI", "Districts"),
      options = layersControlOptions(collapsed = FALSE, position = "topright")) |>
    hideGroup(c("NDVI", "NDWI", "NDBI", "NDCI", "District mean NDVI")) |>

    addEasyButton(easyButton(
      icon = "<span style='font-size:20px;line-height:26px'>&#8962;</span>",
      title = "Reset view",
      onClick = JS(sprintf("function(btn, map){ map.fitBounds([[%f, %f],[%f, %f]]); }",
                           bb[["ymin"]], bb[["xmin"]], bb[["ymax"]], bb[["xmax"]]))))

  # kontrol opsional (dilewati kalau paket/fungsinya tidak ada)
  m <- tryCatch(addMiniMap(m, position = "bottomright", width = 120, height = 120,
                           toggleDisplay = TRUE, minimized = TRUE,
                           tiles = "Esri.WorldGrayCanvas"),
                error = function(e) m)
  m <- tryCatch(addMeasure(m, position = "topleft",
                           primaryLengthUnit = "kilometers",
                           primaryAreaUnit = "sqkilometers",
                           activeColor = "#e76f51", completedColor = "#e76f51"),
                error = function(e) m)
  m <- tryCatch(leaflet.extras::addFullscreenControl(m, position = "topleft"),
                error = function(e) m)

  m |>
    prependContent(
      tags$script(src = "https://cdn.jsdelivr.net/npm/chart.js@4.4.7/dist/chart.umd.min.js"),
      tags$script(HTML(data_js)),
      tags$style(HTML(css))) |>
    onRender(js) |>
    onRender(js_dash)
}


# ==== 7. SIMPAN + CEK UKURAN ==========================================

simpan_widget <- function(m, file) {
  if (GABUNG_SATU_FILE) {
    ok <- tryCatch({ saveWidget(m, file, selfcontained = TRUE, title = judul_web); TRUE },
                   error = function(e) FALSE)
    if (ok) return(invisible(TRUE))
    message("Mode satu file gagal (butuh pandoc dan internet); disimpan sebagai file + folder.")
  }
  saveWidget(m, file, selfcontained = FALSE, title = judul_web)
  invisible(TRUE)
}

ukuran_mb <- function(folder) {
  fl <- list.files(folder, recursive = TRUE, full.names = TRUE)
  sum(file.size(fl)) / 1024^2
}

cat("\nMencari ukuran raster tampilan yang muat dalam", BATAS_MB, "MB...\n")
pilih <- NA
for (fk in FAKTOR) {
  m  <- bangun_peta(fk)
  td <- file.path(tempdir(), paste0("fit_", fk))
  dir.create(td, showWarnings = FALSE, recursive = TRUE)
  simpan_widget(m, file.path(td, "index.html"))
  mb <- ukuran_mb(td)
  cat(sprintf("  raster tampilan %3d m/piksel -> total %.2f MB\n", fk * 10, mb))
  pilih <- fk
  if (mb <= BATAS_MB) break
}
if (mb > BATAS_MB) {
  warning("Ukuran masih di atas batas pada resolusi terkasar. ",
          "Tambahkan angka lebih besar di FAKTOR atau naikkan SIMPLIFIKASI_M.")
}

# simpan hasil akhir ke folder baru (folder web lama tidak ditimpa)
web <- paste0(out, "web_5mb")
unlink(web, recursive = TRUE)
dir.create(web, showWarnings = FALSE)
simpan_widget(m, file.path(web, "index.html"))
cat(sprintf("\nTersimpan: %s\nTotal ukuran: %.2f MB (batas %d MB), raster tampilan %d m/piksel\n",
            web, ukuran_mb(web), BATAS_MB, pilih * 10))

# tampil di panel Viewer RStudio
print(m)