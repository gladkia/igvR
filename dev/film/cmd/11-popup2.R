html <- '<div style="padding:30px;background:beige"><h3>eQTL details coming soon</h3></div>'
setTrackClickFunction(igv, list(arguments = "track, popoverData",
    body = sprintf("return('%s')", html)))
