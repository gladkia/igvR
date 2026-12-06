# Specify the reference genome, currently limited to hg38, hg19, mm10, tair10.

Specify the reference genome, currently limited to hg38, hg19, mm10,
tair10.

## Usage

``` r
# S4 method for class 'igvR'
setGenome(obj, genomeName)
```

## Arguments

- obj:

  An object of class igvR

- genomeName:

  A character string, one of "hg38", "hg19", "mm10", "tair10"

## Value

An empty string, an error message if the requested genome is not yet
supported

## Details

On the widget transport (`options(igvR.transport = "widget")`) the
widget is re-rendered with the spec from
[`igvShiny::parseAndValidateGenomeSpec()`](https://gladkia.github.io/igvShiny/reference/parseAndValidateGenomeSpec.html)
(new transport opened in the viewer, old one closed once the new page
reports igvReady; the igvR object is kept). The wait is bounded by
`getOption("igvR.timeout", 30)`.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "mm10")
   }
```
