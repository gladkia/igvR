# zoom the genome view in by a factor of 2

zoom the genome view in by a factor of 2

## Usage

``` r
# S4 method for class 'igvR'
zoomIn(session, id)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  not used by igvR (an igvR object is bound to one viewer); leave it out

## Value

`""`; on the widget transport invisibly, once the request is sent

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
   zoomIn(igv)
}
```
