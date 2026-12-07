# Create an igvR object

The igvR class provides an R interface to igv.js, a rich, interactive,
full-featured, javascript browser-based genome browser. igvR renders
igvShiny's htmlwidget: `igvR()` starts a local web server on a random
port, serves the widget page and opens it in the RStudio/Positron Viewer
or the default browser, with a WebSocket connection between R and the
page. After specifying the reference genome, any number of genome tracks
may be created, displayed, and navigated.

## Usage

``` r
igvR(
  portRange = NULL,
  host = NULL,
  title = "igvR",
  browserFile = NULL,
  quiet = TRUE
)
```

## Arguments

- portRange:

  deprecated and ignored: the port is chosen at random. Will be removed
  in the next release

- host:

  deprecated and ignored: the server always binds 127.0.0.1. Will be
  removed in the next release

- title:

  Used for the web browser window, "igvR" by default

- browserFile:

  deprecated and ignored: the page is igvShiny's widget, served by igvR
  itself. Will be removed in the next release

- quiet:

  A logical variable controlling verbosity during execution

## Value

An object of the igvR class

## Examples

``` r
if (interactive()) {
   igv <- igvR(title = "igv demo")
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
     #---------------------------------------------------------------
     # an easy transparent way to create a bed track
     #---------------------------------------------------------------
   base.loc <- 88883100
   tbl <- data.frame(chrom = rep("chr5", 3),
                     start = c(base.loc, base.loc + 100, base.loc + 250),
                     end = c(base.loc + 50, base.loc + 120, base.loc + 290),
                     name = c("a", "b", "c"),
                     score = runif(3),
                     strand = rep("*", 3),
                     stringsAsFactors = FALSE)

   track <- DataFrameAnnotationTrack("dataframeTest", tbl, color = "red", displayMode = "EXPANDED")
   displayTrack(igv, track)
   showGenomicRegion(igv, sprintf("chr5:%d-%d", base.loc - 100, base.loc + 350))
   } # if interactive

#---------------------------------------------------------------------------------------------------
```
