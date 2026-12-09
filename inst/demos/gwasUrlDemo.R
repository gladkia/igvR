library(igvR)
igv <- igvR()
setGenome(igv, "hg38")
showGenomicRegion(igv, "all")
url <- "https://raw.githubusercontent.com/igvteam/igv-data/refs/heads/main/data/demo/gwas_sample.tsv.gz"
track <- GWASUrlTrack("robinson", url,chrom.col=12, pos.col=13, pval.col=28)
displayTrack(igv, track)
