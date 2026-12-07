svg <- file.path(tempdir(), "igv.svg")
saveToSVG(igv, svg)
file.size(svg)
