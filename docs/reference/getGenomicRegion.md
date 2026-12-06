# Obtain the chromosome and coordiates of the currently displayed genomic region.

Some caution is needed with this function when called right after a
lengthy browser operation - of which the main example is display a
GenomicAlignmentTrack. igv.js does not at present allow us to delay the
return from javascript pending completion of the track rendering. This
does not pose much of a problem when you manipulate igv in the browser
from R in normal interactive mode: simply wait for your last command to
complete. But if you are running in programmatic mode, as we do when
testing igvR, then caution is advised. See the test_displayAlignment
function in unitTests/test_igvR.R.

## Usage

``` r
# S4 method for class 'igvR'
getGenomicRegion(session, id)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  not used by igvR (an igvR object is bound to one viewer); leave it out

## Value

A list with five fields: chrom (character), start (integer), end
(integer), width (numeric) and string (character); if the browser has no
region yet, the character string "genomic region not available, please
try again in a few moments"

## Details

On the widget transport (`options(igvR.transport = "widget")`) the
request goes to igvShiny's getGenomicRegion handler; the wait is bounded
by `getOption("igvR.timeout", 30)`. With igvShiny \>= 1.11.3 the request
carries an id and the reply (input `currentGenomicRegionReply.igvR`)
reports the region after the searches already issued; with an older
igvShiny the reply is the page's cached region and can lag a
[`showGenomicRegion()`](showGenomicRegion.md) still in progress; there
the call first waits 0.3 s for events in flight, on top of the timeout.
The reply is parsed exactly like the default path's, so the returned
shape is unchanged.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
   getGenomicRegion(igv)
     # list(chrom="chr5", start=88717241, end=88884466, width=167226,
     #      string="chr5:88,717,241-88,884,466")
   }
```
