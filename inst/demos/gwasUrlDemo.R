igv <- start.igv("all", "hg38")
url <- "https://raw.githubusercontent.com/igvteam/igv-data/refs/heads/main/data/demo/gwas_sample.tsv.gz"
track <- GWASUrlTrack("robinson", url,chrom.col=12, pos.col=13, pval.col=28)
displayTrack(igv, track)
