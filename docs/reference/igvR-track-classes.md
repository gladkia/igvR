# Track classes re-exported from igvShiny

The track classes, their constructors and `trackInfo`/`trackSize` are
igvShiny's (\>= 1.9.52), re-exported unchanged so
[`library(igvR)`](https://gladkia.github.io/igvR/) provides the same
track API as before. Objects built by these constructors are igvShiny
objects (`attr(class(x), "package") == "igvShiny"`); igvR's widget
transport accepts them. See the igvShiny documentation of each
constructor for arguments and defaults; NEWS for 1.35.10 lists the
behaviour differences from igvR's former own implementations.

## See also

[`igvShiny::Track`](https://gladkia.github.io/igvShiny/reference/Track-class.html),
[`igvShiny::loadTrack`](https://gladkia.github.io/igvShiny/reference/loadTrack.html)

## Examples

``` r
tbl <- data.frame(chrom = "chr5", start = 88883100, end = 88883150,
                  name = "a", stringsAsFactors = FALSE)
track <- DataFrameAnnotationTrack("demo", tbl, color = "blue")
is(track, "DataFrameAnnotationTrack")
#> [1] TRUE
trackInfo(track)
#> $trackType
#> [1] "annotation"
#> 
#> $fileFormat
#> [1] "bed"
#> 
#> $source
#> [1] "file"
#> 
#> $class
#> [1] "DataFrameAnnotationTrack"
#> 
```
