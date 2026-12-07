setTrackClickFunction(igv, list(arguments = "track, popoverData", body = "
  if (!popoverData || !popoverData.length) return false;
  var html = '<ul>';
  popoverData.forEach(function(nv) {
    if (nv.name) html += '<li><b>' + nv.name + ':</b> ' + nv.value + '</li>';
  });
  return html + '</ul>';"))
