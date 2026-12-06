# Set the visible region, by explicit chromLoc string, or by named features in any curently loaded annotation tracks

Set the visible region, by explicit chromLoc string, or by named
features in any curently loaded annotation tracks

## Usage

``` r
# S4 method for class 'igvR'
showGenomicRegion(session, id, region)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  the region when given positionally, `showGenomicRegion(igv, "MEF2C")`;
  leave it out when passing `region = `

- region:

  A genomic location (rendered "chr5:9,234,343-9,236,000" or as a list:
  list(chrom="chr9", start=9234343, end=9236000)) or a labeled
  annotation in a searchable track, often a gene symbol, eg "MEF2C"

## Value

""

## Details

On the widget transport (`options(igvR.transport = "widget")`) the
region is sent to igvShiny's showGenomicRegion handler (message
`list(region = regionString, elementID = "igvR")`), which calls
`igvBrowser.search()`. Like igvShiny's own sender, this does not wait
for the search to land; a following
[`getGenomicRegion()`](getGenomicRegion.md) reads the region the page
has reached.

`showGenomicRegion`, `getGenomicRegion` and `removeTracksByName` are
igvShiny's S4 generics, re-exported by igvR with a method for the igvR
class, so the order in which igvR and igvShiny are attached does not
matter.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
   x <- getGenomicRegion(igv)
      #--------------------
      # zoom out 2kb
      #--------------------
   showGenomicRegion(igv, with(x, sprintf("%s:%d-%d", chrom, start - 1000, end + 1000)))
   }
```
