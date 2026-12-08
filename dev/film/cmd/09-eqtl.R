removeTracksByName(igv, "bam demo")
set.seed(17)
n <- 20
pos <- sort(sample(106060000:106090000, n))
pvalue <- signif(10^-runif(n, 1, 8), 3)
beta <- round(rnorm(n, 0, 0.3), 3)
eqtl <- data.frame(chrom = "chr2", start = pos, end = pos + 10,
                   name = sprintf("rs_demo_%02d|p=%s|beta=%s", seq_len(n), pvalue, beta),
                   score = as.integer(round(-log10(pvalue) * 100)), strand = ".")
displayTrack(igv, DataFrameAnnotationTrack("eQTL data", eqtl, color = "darkBlue"))
p <- pos[10]   # one variant in the middle of the view
showGenomicRegion(igv, sprintf("chr2:%d-%d", p - 145, p + 155))
