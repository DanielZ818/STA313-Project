/* ============================================================================
 * Leaflet MarkerCluster Helper — Owned by Tanmay
 *
 * Usage in R/mod_map.R:
 *   leaflet::markerClusterOptions(
 *     iconCreateFunction = htmlwidgets::JS("window.atlasClusterIcon")
 *   )
 * Attach each marker's numeric 0-1 share via `options = markerOptions(...)`
 * or read child values inside `cluster.getAllChildMarkers()` to colour the
 * cluster circle by median share using the 4 report.pdf bins:
 *   < 5%   : #ACC5BA
 *   5-10%  : #52877B
 *   10-20% : #286D64
 *   >= 20% : #203F3B
 *   missing: #9FB1A8
 * ========================================================================== */

window.atlasClusterIcon = function (cluster) {
  var markers = cluster.getAllChildMarkers();
  var vals = [];
  for (var i = 0; i < markers.length; i++) {
    var v = markers[i].options && markers[i].options.shareValue;
    if (typeof v === "number" && !isNaN(v)) {
      vals.push(v);
    }
  }

  var bg = "#9FB1A8";
  if (vals.length > 0) {
    vals.sort(function (a, b) { return a - b; });
    var mid = Math.floor(vals.length / 2);
    var med = vals.length % 2 !== 0 ? vals[mid] : (vals[mid - 1] + vals[mid]) / 2;
    if (med < 0.05) bg = "#ACC5BA";
    else if (med < 0.10) bg = "#52877B";
    else if (med < 0.20) bg = "#286D64";
    else bg = "#203F3B";
  }

  var textColor = (bg === "#ACC5BA" || bg === "#9FB1A8") ? "#203F3B" : "#FFFFFF";
  var count = cluster.getChildCount();

  return L.divIcon({
    html: '<div style="background:' + bg + ";color:" + textColor +
      ';width:34px;height:34px;line-height:34px;border-radius:50%;' +
      'text-align:center;font-weight:700;font-size:12px;' +
      'border:2px solid #FFFFFF;box-shadow:0 1px 4px rgba(0,0,0,0.2);">' +
      count + "</div>",
    className: "atlas-cluster-icon",
    iconSize: L.point(34, 34)
  });
};
