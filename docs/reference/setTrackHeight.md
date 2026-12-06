# Set the height of a named track

Set the height of a named track

## Usage

``` r
# S4 method for class 'igvR'
setTrackHeight(session, id, trackName, newHeight)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  the track name when given positionally,
  `setTrackHeight(igv, "GENES", 200)`; leave it out when passing
  `trackName = `

- trackName:

  a character string (or the height, when the name is given
  positionally)

- newHeight:

  integer, in pixels

## Value

`""`; on the widget transport invisibly, once the request is sent

## See also

getTrackNames

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
   tbl <- data.frame(chrom = "chr5", start = 88883100, end = 88883150,
                     name = "a", stringsAsFactors = FALSE)
   displayTrack(igv, DataFrameAnnotationTrack("demo", tbl))
   setTrackHeight(igv, "demo", 150)
}
```
