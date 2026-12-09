library(igvR)
igv <- igvR()


setCustomGenome(igv,
                id="hg38",
                genomeName="Human (GRCh38/hg38)",
                fastaURL="https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa",
                fastaIndexURL="https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa.fai",
                initialLocus="chr5:88,621,308-89,001,037")

fasta.file <- "https://raw.githubusercontent.com/gladkia/igvR/master/inst/extdata/sarsGenome/Sars_cov_2.ASM985889v3.dna.toplevel.fa"
fastaIndex.file <- "https://raw.githubusercontent.com/gladkia/igvR/master/inst/extdata/sarsGenome/Sars_cov_2.ASM985889v3.dna.toplevel.fa.fai"
annotation.file <- "https://raw.githubusercontent.com/gladkia/igvR/master/inst/extdata/sarsGenome/Sars_cov_2.ASM985889v3.101.gff3"

Sys.sleep(2)

setCustomGenome(igv,
                id="Sars_cov_2",
                genomeName="Sars_cov_2.ASM985889v3",
                fastaURL=fasta.file,
                fastaIndexURL=fastaIndex.file,
                geneAnnotationURL=annotation.file)

