/* ============================================================================
 * Leaflet MarkerCluster Helper — Owned by Tanmay
 *
 * Cluster icons for Figure 1: each cluster is filled by the median share of
 * its schools, using the same classes as the dots and the map key.
 *
 * R/mod_map.R calls atlasClusterIcon(cluster, classes) from the cluster
 * options, passing the colour classes so the colours live only in R:
 *   classes = { breaks: [0.05, 0.10, 0.20],
 *               fills: [<4 bin colours>], missing: <grey> }
 * Each marker carries its share (0-1, or null) as options.shareValue.
 * ========================================================================== */

function atlasMedian(values) {
  var sorted = values.slice().sort(function (a, b) { return a - b; });
  var mid = Math.floor(sorted.length / 2);
  return sorted.length % 2 === 1 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
}

// Same rule as bin_background_share() in R: a value equal to a break goes
// in the class above it.
function atlasClassFill(value, classes) {
  for (var i = 0; i < classes.breaks.length; i++) {
    if (value < classes.breaks[i]) return classes.fills[i];
  }
  return classes.fills[classes.fills.length - 1];
}

// White text on dark fills, dark text on light ones.
function atlasTextColour(hex) {
  var r = parseInt(hex.substr(1, 2), 16);
  var g = parseInt(hex.substr(3, 2), 16);
  var b = parseInt(hex.substr(5, 2), 16);
  var brightness = 0.299 * r + 0.587 * g + 0.114 * b;
  return brightness < 150 ? "#FFFFFF" : "#203F3B";
}

window.atlasClusterIcon = function (cluster, classes) {
  var markers = cluster.getAllChildMarkers();
  var values = [];
  for (var i = 0; i < markers.length; i++) {
    var v = markers[i].options.shareValue;
    if (typeof v === "number" && !isNaN(v)) values.push(v);
  }

  var fill = values.length > 0 ? atlasClassFill(atlasMedian(values), classes) : classes.missing;
  var count = cluster.getChildCount();

  // Fixed size that grows a little per digit, so big clusters don't swamp the map.
  var size = 24 + 5 * String(count).length;

  return L.divIcon({
    html: '<div class="atlas-cluster-bubble" style="background-color:' + fill +
      "; color:" + atlasTextColour(fill) +
      // line-height is 4px smaller to allow for the 2px white border in map.css
      "; width:" + size + "px; height:" + size + "px; line-height:" + (size - 4) + 'px;">' +
      count + "</div>",
    className: "atlas-cluster-icon",
    iconSize: L.point(size, size)
  });
};
