# Get entire igv browser image in svg

Get entire igv browser image in svg

## Usage

``` r
# S4 method for class 'igvR'
saveToSVG(session, id, requestId = NULL)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  character string, the name of the file to which the svg text will be
  written: `saveToSVG(igv, "view.svg")`. igvShiny's generic has no
  `filename` argument, so the file name is given positionally (or as
  `id = `)

- requestId:

  not used by igvR (it numbers its own requests); leave it out

## Value

A character string: the number of characters written, and the file

## Details

On the widget transport the SVG comes from igvShiny's saveToSVG handler,
after the track loads and removals already sent; the file is written
here, in R. The wait is bounded by `getOption("igvR.timeout", 30)`.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
   saveToSVG(igv, tempfile(fileext = ".svg"))
}
```
