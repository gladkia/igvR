# Basic facts about a track (from igvShiny)

`trackInfo` and `trackSize` are igvShiny's S4 generics, re-exported by
igvR. `trackInfo` returns a list with trackType, fileFormat, source and
class; `trackSize` the number of features (NA when the track holds no
data of its own).

## Arguments

- obj:

  An object of base class Track

## Value

`trackInfo`: a list with four fields. `trackSize`: the number of
features, or NA.

## Examples

``` r
tbl <- data.frame(chrom = "chr1", start = 100, end = 200,
                  stringsAsFactors = FALSE)
track <- DataFrameAnnotationTrack("demo", tbl)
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
trackSize(track)
#> [1] 1
```
