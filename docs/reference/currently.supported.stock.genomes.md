# currently.supported.stock.genomes

a helper function for mostly internal use, obtains the genome codes
(e.g. 'hg38') supported by igv.js

## Usage

``` r
currently.supported.stock.genomes(test = FALSE)
```

## Arguments

- test:

  logical

## Value

an list of short genome codes, e.g., "hg38", "dm6", "tair10"

## Examples

``` r
# test = TRUE: the built-in list, no network access
currently.supported.stock.genomes(test = TRUE)
#> [1] "hg38"    "hg19"    "mm10"    "tair10"  "rhos"    "custom"  "dm6"    
#> [8] "sacCer3"
```
