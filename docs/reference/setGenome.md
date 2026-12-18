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

The widget is re-rendered with the spec from
[`igvShiny::parseAndValidateGenomeSpec()`](https://gladkia.github.io/igvShiny/reference/parseAndValidateGenomeSpec.html)
on a new transport; the old one is closed once the new page reports
igvReady, and the igvR object is kept. The open tab moves to the new
page. A new tab or viewer page opens when no page is connected, or when
the connected page has not left within `getOption("igvR.navWait", 3)`
seconds (a viewer that keeps its page in place, such as Positron's
webview Viewer). The new page then has `getOption("igvR.timeout", 30)`
seconds to report igvReady. Right after
[`igvR()`](https://gladkia.github.io/igvR/reference/igvR-class.md) the
first page may still be loading: it is waited for up to
`getOption("igvR.pageWait", 10)` seconds. If the switch fails after the
tab has moved, the tab returns to the old genome, reloaded: tracks and
locus shown before the call are not restored.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "mm10")
   }
```
