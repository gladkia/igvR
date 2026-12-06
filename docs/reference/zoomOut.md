# zoom the genome view out by a factor of 2

zoom the genome view out by a factor of 2

## Usage

``` r
# S4 method for class 'igvR'
zoomOut(session, id)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  not used by igvR (an igvR object is bound to one viewer); leave it out

## Value

`""`; on the widget transport invisibly, once the request is sent

## Details

`zoomIn`, `zoomOut`, `getTrackNames`, `setTrackHeight`,
`showTrackLabels` and `saveToSVG` are igvShiny's S4 generics,
re-exported by igvR with a method for the igvR class. On the widget
transport (`options(igvR.transport = "widget")`) they send igvShiny's
own messages.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
   zoomOut(igv)
}
```
