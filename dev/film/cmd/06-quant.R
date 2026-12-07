showGenomicRegion(igv, "chr1:7,429,602-7,484,987")
count <- 10000
tbl <- data.frame(chr = "chr1",
                  start = 7434000 + seq(1, length.out = count, by = 5),
                  value = 10 * (runif(count) - 0.5))
tbl$end <- tbl$start + 2
tbl <- tbl[, c("chr", "start", "end", "value")]
displayTrack(igv, DataFrameQuantitativeTrack("wiggish", tbl,
             color = "blue", trackHeight = 120, autoscale = FALSE, min = -1, max = 1))
bed5 <- data.frame(chr = "chr1", start = c(7432951, 7437000, 7438000),
                   end = c(7436000, 7437500, 7440000), value = c(-2.239, 3.0, 0.5))
displayTrack(igv, DataFrameQuantitativeTrack("bed5 +/-", bed5,
             color = "red", trackHeight = 80, autoscale = TRUE))
