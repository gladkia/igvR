setTrackClickFunction(igv, NULL)   # back to igv.js popups
removeTracksByName(igv, "eQTL data")
base <- 88883100
motifs <- data.frame(chrom = "chr5", start = c(base, base + 100, base + 250),
                     end = c(base + 50, base + 120, base + 290),
                     name = c("MotifDb::Hsapiens-HOCOMOCOv10-MEF2C_HUMAN.H10MO.C",
                              "fubar", "MotifDb::Hsapiens-jaspar2018-MEF2C-MA0497.1"),
                     score = 0.5, strand = "*")
displayTrack(igv, DataFrameAnnotationTrack("motifLogoDemo", motifs,
             color = "darkGreen", displayMode = "EXPANDED"))
enableMotifLogoPopups(igv, TRUE)
showGenomicRegion(igv, sprintf("chr5:%d-%d", base - 125, base + 175))
