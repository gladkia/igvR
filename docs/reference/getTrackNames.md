# Get the names of all the tracks currently displayed in igv

Get the names of all the tracks currently displayed in igv

## Usage

``` r
# S4 method for class 'igvR'
getTrackNames(session, id, requestId = NULL)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  not used by igvR (an igvR object is bound to one viewer); leave it out

- requestId:

  not used by igvR (it numbers its own requests); leave it out

## Value

A character vector

## Details

On the widget transport the names come from igvShiny's getTrackNames
handler, after the track loads and removals already sent; unnamed views
(the ideogram, the ruler) are left out. The wait is bounded by
`getOption("igvR.timeout", 30)`.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg19")
   getTrackNames(igv) # "Gencode v18"
   }
```
