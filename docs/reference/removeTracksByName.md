# Remove named tracks

Remove named tracks

## Usage

``` r
# S4 method for class 'igvR'
removeTracksByName(session, id, trackNames)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  the track names when given positionally,
  `removeTracksByName(igv, "GENES")`; leave it out when passing
  `trackNames = `

- trackNames:

  a character vector

## Value

`""`: on the default BrowserViz transport once the browser acknowledges
the removal, on the widget transport (invisibly) once the request is
sent

## Details

On the widget transport (`options(igvR.transport = "widget")`) the names
are sent to igvShiny's removeTracksByName handler (message
`list(trackNames = trackNames, elementID = "igvR")`); like igvShiny's
own sender this does not wait for a reply. Returns "" (invisible).

## See also

getTrackNames

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg19")
   showGenomicRegion(igv, "MEF2C")
     # create three arbitrary tracks
   base.loc <- 88883100
   tbl <- data.frame(chrom = rep("chr5", 3),
                     start = c(base.loc, base.loc + 100, base.loc + 250),
                     end = c(base.loc + 50, base.loc + 120, base.loc + 290),
                     name = c("a", "b", "c"),
                     score = runif(3),
                     strand = rep("*", 3),
                     stringsAsFactors = FALSE)
   track.1 <- DataFrameAnnotationTrack("track.1", tbl, color = "red", displayMode = "SQUISHED")
   track.2 <- DataFrameAnnotationTrack("track.2", tbl, color = "blue", displayMode = "SQUISHED")
   track.3 <- DataFrameAnnotationTrack("track.3", tbl, color = "green", displayMode = "SQUISHED")
   displayTrack(igv, track.1)
   displayTrack(igv, track.2)
   displayTrack(igv, track.3)
   removeTracksByName(igv, "track.2")
     #----------------------------------------
     # bulk removal of the remaining tracks,
     # but leave the h19 reference track
     #----------------------------------------
   removeTracksByName(igv, getTrackNames(igv)[-1])
   }
```
