suppressPackageStartupMessages(library(GenomicAlignments))
bamFile <- system.file(package = "igvR", "extdata", "tumor.bam")
showGenomicRegion(igv, "chr21:10,397,772-10,403,883")
which <- GRanges("21", IRanges(10399760, 10401370))
x <- readGAlignments(bamFile, use.names = TRUE,
                     param = ScanBamParam(which = which, what = scanBamWhat()))
length(x)
displayTrack(igv, GenomicAlignmentTrack("bam demo", x,
             visibilityWindow = 2000000, trackHeight = 400))
