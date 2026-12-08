# Validate a genome specification (from igvShiny)

`parseAndValidateGenomeSpec` is igvShiny's function, re-exported by
igvR: it checks a stock genome name, or a custom genome's fasta, index
and optional annotation (local files or URLs), and returns the genome
options list igvShiny and igvR's widget transport use.

## Value

a list of genome options, with `validated = TRUE`

## See also

[`parseAndValidateGenomeSpec`](https://gladkia.github.io/igvShiny/reference/parseAndValidateGenomeSpec.html)
for the arguments;
[`get_css_genomes`](https://gladkia.github.io/igvShiny/reference/get_css_genomes.html)
for the stock genome names it accepts
([`currently.supported.stock.genomes()`](https://gladkia.github.io/igvR/reference/currently.supported.stock.genomes.md)
is igvR's legacy built-in list and can name genomes this function
rejects)

## Examples

``` r
dir <- system.file(package = "igvR", "extdata", "sarsGenome")
fasta <- file.path(dir, "Sars_cov_2.ASM985889v3.dna.toplevel.fa")
spec <- parseAndValidateGenomeSpec(genomeName = "SARS-CoV-2",
                                   initialLocus = "all",
                                   stockGenome = FALSE,
                                   dataMode = "localFiles",
                                   fasta = fasta,
                                   fastaIndex = paste0(fasta, ".fai"))
spec$validated
#> [1] TRUE
```
