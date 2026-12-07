# turn mottif log popups on or off

Some tracks represent transcription factor binding sites, traditionally
represented as a motif logo. use this method to enable that capability -
which depends upon a properly constructed tbl.regions data.frame in a
DataFrameAnnotationTrack: in addition to the usual (and mandatory)
chrom, start, and end columns. To enable track-click popups over binding
site, tbl.regions data.frame must also have a "name" column, which this
format, by example: "MotifDb::Hsapiens-HOCOMOCOv10-MEF2C_HUMAN.H10MO.C"
The first part of the name, "MotifDb::", tells igv you want to view the
specified MotifDb pwm (motif logo, a matrix) when the binding site track
element is clicked.

Limitations: This method only works after a call to setGenome(igv, "your
genome of interest"). It only works with DataFrameAnnotationTrack
objects (for now) Not available yet on the igvShiny widget transport: it
needs an igvShiny popover hook that is not designed yet; the method
returns in a later igvR release.

## Usage

``` r
# S4 method for class 'igvR'
enableMotifLogoPopups(obj, status)
```

## Arguments

- obj:

  An object of class igvR

- status:

  TRUE or FALSE

## Value

No return value: this method currently raises an error (see the
limitations above)

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   # errors until igvShiny gains a popover hook (later igvR release)
   try(enableMotifLogoPopups(igv, TRUE))
   }
```
