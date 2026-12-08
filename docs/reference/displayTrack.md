# display the specified track in igv

display the specified track in igv

## Usage

``` r
# S4 method for class 'igvR'
displayTrack(obj, track, deleteTracksOfSameName = TRUE)
```

## Arguments

- obj:

  An object of class igvR

- track:

  An object of some terminal (leaf) subclass of Track (the Track classes
  are re-exported from igvShiny)

- deleteTracksOfSameName:

  logical, default TRUE

## Value

""

## Details

The track is handed to
`igvShiny::loadTrack(tr$session, tr$id, track, deleteTracksOfSameName = ...)`,
which sends igvShiny's own message to the igvShiny.js handler of the
track's class; like igvShiny's senders this does not wait for the
browser to finish rendering. Types igvShiny cannot load through the
transport raise a clear error naming the type: a url `VariantTrack`
(igvShiny has no browser handler for url vcf tracks). MotifDb-named
annotation elements get a motif logo png written into the object's own
tracks directory (needs the suggested packages MotifDb and seqLogo);
click popups over them are enabled with
[`enableMotifLogoPopups`](https://gladkia.github.io/igvR/reference/enableMotifLogoPopups.md).
GWAS tracks are mapped onto igvShiny's `loadGwasTrack` /
`loadGwasTrackFlexibleSource` messages.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showGenomicRegion(igv, "MEF2C")
   base.loc <- 88883100
   tbl <- data.frame(chrom = rep("chr5", 3),
                     start = c(base.loc, base.loc + 100, base.loc + 250),
                     end = c(base.loc + 50, base.loc + 120, base.loc + 290),
                     name = c("a", "b", "c"),
                     score = runif(3),
                     strand = rep("*", 3),
                     stringsAsFactors = FALSE)
   track <- DataFrameAnnotationTrack("dataframeTest", tbl, color = "red",
                                      displayMode = "EXPANDED")
   showGenomicRegion(igv, "chr5:88,881,962-88,885,045")
   displayTrack(igv, track)
   }
```
