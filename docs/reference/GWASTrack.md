# Deprecated alias for GWASTableTrack

`GWASTrack()` was renamed to
[`GWASTableTrack()`](https://gladkia.github.io/igvR/reference/GWASTableTrack-class.md)
when the track classes moved to igvShiny (which has its own, different
GWASTrack class). The old name stays for one release: it warns and
returns a `GWASTableTrack`. Arguments are unchanged.

## Usage

``` r
GWASTrack(
  trackName,
  table,
  chrom.col,
  pos.col,
  pval.col,
  colorTable = list(),
  autoscale = TRUE,
  min = 0,
  max = 10,
  trackHeight = 50,
  visibilityWindow = 1e+05
)
```

## Arguments

- trackName:

  A character string, used as track label by igv.

- table:

  data.frame of 6 or more columns

- chrom.col:

  numeric, the column number of the chromosome column

- pos.col:

  numeric, the column number of the position column

- pval.col:

  numeric, the column number of the GWAS pvalue column

- colorTable:

  a named list of CSS colors, by chromosome name

- autoscale:

  logical, controls how min and max of the y-axis are determined

- min:

  numeric when autoscale is FALSE, use this minimum y

- max:

  numeric when autoscale is FALSE, use this maximum y

- trackHeight:

  track height in pixels

- visibilityWindow:

  maximum window size in base pairs for which data is displayed

## Value

A GWASTableTrack object

## Examples

``` r
tbl <- data.frame(chrom = c("1", "2"), pos = c(1000, 2000),
                  pval = c(0.01, 0.5), stringsAsFactors = FALSE)
track <- suppressWarnings(GWASTrack("gwas", tbl,
                                    chrom.col = 1, pos.col = 2, pval.col = 3))
```
