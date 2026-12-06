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

""

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   setTrackClickFunction(igv, list(arguments = "track, popoverData",
                                   body = "return 'clicked';"))
}
```
