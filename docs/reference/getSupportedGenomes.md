# Get the shorthand codes (eg, "hg38") for the genomes currently supported by our use of igv.js

Get the shorthand codes (eg, "hg38") for the genomes currently supported
by our use of igv.js

## Usage

``` r
# S4 method for class 'igvR'
getSupportedGenomes(obj)
```

## Arguments

- obj:

  An object of class igvR

## Value

A character vector, the short form names of the currently supported
genomes

## Details

On the widget transport (`options(igvR.transport = "widget")`) this
answers from the built-in offerings without a browser round-trip or
network access (the same list as
`currently.supported.stock.genomes(test = TRUE)` and
[`igvShiny::get_basic_genomes()`](https://gladkia.github.io/igvShiny/reference/get_basic_genomes.html)).
Stock genomes still need network access in the browser itself when
loaded.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   getSupportedGenomes(igv)
   }
```
