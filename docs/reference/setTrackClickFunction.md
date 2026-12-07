# Specify (supply) the javascript function run on track click event

Specify (supply) the javascript function run on track click event

## Usage

``` r
# S4 method for class 'igvR'
setTrackClickFunction(obj, javascriptFunction)
```

## Arguments

- obj:

  An object of class igvR

- javascriptFunction:

  expressed as a 2-element named list: body + args

## Value

No return value: this method currently raises an error (see details)

## Details

Not available yet on the igvShiny widget transport: it needs an igvShiny
popover hook that is not designed yet. The method returns in a later
igvR release.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   # errors until igvShiny gains a popover hook (later igvR release)
   try(setTrackClickFunction(igv, list(arguments = "track, popoverData",
                                       body = "return 'clicked';")))
}
```
