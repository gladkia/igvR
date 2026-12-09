library(igvR)
library(VariantAnnotation)

  url.data.size <- function(url){
     url.info <- system(sprintf("curl -I -L %s", url), intern=TRUE, ignore.stderr=TRUE)
        # HTTP/2 servers send the header in lower case; after redirects
        # (-L) the last one is the file's
     file.length.raw.text <- tail(url.info[grep("^content-length:", url.info, ignore.case=TRUE)], 1)
     if (length(file.length.raw.text) == 0) return(NA_real_)  # no header: size unknown
        # for instance:  "content-length: 16048144961\r"
     as.numeric(sub("\\r", "", strsplit(file.length.raw.text, ": ")[[1]][2]))
     }

  url.exists <- function(url){
     isTRUE(url.data.size(url) > 0)
     }

# The AMP-AD (NIA-1898) VCF subsets used here came from access-controlled
# Synapse data on a host that is gone (#45); they are not republished.
igv <- igvR()
setGenome(igv, "hg19")
showGenomicRegion(igv, "chr22")
f <- system.file("extdata", "chr22.vcf.gz", package="VariantAnnotation")
vcf <- readVcf(f, "hg19")
     # get oriented around the contents of this vcf
start <- 50586118
end   <- 50633733
roi <- GRanges(seqnames="22", ranges=IRanges(start=start, end=end))
     # names=c("gene_79087", "gene_644186")))
vcf.sub <- readVcf(f, "hg19", param=roi)
track <- VariantTrack("chr22-tiny", vcf.sub, displayMode="COLLAPSED")
showGenomicRegion(igv, sprintf("chr22:%d-%d", start-10000, end+10000))
displayTrack(igv, track)


showGenomicRegion(igv, "chr22:50301422-50312106")

# try another remote ffile
url2 <- "https://raw.githubusercontent.com/igvteam/igv-data/refs/heads/main/data/test/vcf/nstd186.GRCh38.variant_call.vcf.gz"
url.exists(url2)
roi2 <- GRanges(seqnames="22", IRanges(start=1, end=50320248))
vcf2 <- readVcf(url2, "hg38", roi2)
   # roi2 reads chromosome 22, so show chr22
setGenome(igv, "hg38")
showGenomicRegion(igv, "chr22")
track <- VariantTrack("nstd186", vcf2, visibilityWindow=-1)
displayTrack(igv, track)


mtx.geno <- geno(vcf2)$GT
dim(mtx.geno)  # NULL: this structural-variant vcf has no genotype columns

tbl.info <- as.data.frame(info(vcf2))
dim(tbl.info)

vcf2


fl <- system.file("extdata", "ex2.vcf", package="VariantAnnotation")
vcf <- readVcf(fl, "hg19", verbose=TRUE)
vcf

