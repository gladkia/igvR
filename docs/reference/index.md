# Package index

## Start a session

- [`igvR()`](https://gladkia.github.io/igvR/reference/igvR-class.md) :
  Create an igvR object
- [`show(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/show-igvR.md)
  : Print a short summary of an igvR object
- [`setBrowserWindowTitle()`](https://gladkia.github.io/igvR/reference/setBrowserWindowTitle.md)
  : Set the browser window (page) title
- [`ping(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/ping.md)
  : Test the connection between your R session and the webapp
- [`closeWebSocket()`](https://gladkia.github.io/igvR/reference/closeWebSocket.md)
  : Close the igvR browser connection

## Genomes

- [`setGenome(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/setGenome.md)
  : Specify the reference genome, currently limited to hg38, hg19, mm10,
  tair10.
- [`getSupportedGenomes(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/getSupportedGenomes.md)
  : Get the shorthand codes (eg, "hg38") for the genomes currently
  supported by our use of igv.js
- [`currently.supported.stock.genomes()`](https://gladkia.github.io/igvR/reference/currently.supported.stock.genomes.md)
  : currently.supported.stock.genomes
- [`setCustomGenome(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/setCustomGenome.md)
  : Specify the reference genome you wish to use, via full specification
  of all urls
- [`parseAndValidateGenomeSpec`](https://gladkia.github.io/igvR/reference/parseAndValidateGenomeSpec.md)
  : Validate a genome specification (from igvShiny)

## Navigation

- [`showGenomicRegion(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/showGenomicRegion.md)
  : Set the visible region, by explicit chromLoc string, or by named
  features in any curently loaded annotation tracks
- [`getGenomicRegion(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/getGenomicRegion.md)
  : Obtain the chromosome and coordiates of the currently displayed
  genomic region.
- [`zoomIn(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/zoomIn.md)
  : zoom the genome view in by a factor of 2
- [`zoomOut(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/zoomOut.md)
  : zoom the genome view out by a factor of 2

## Tracks

- [`igvR-track-classes`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`Track`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`igvAnnotationTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`DataFrameAnnotationTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GRangesAnnotationTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`UCSCBedAnnotationTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`QuantitativeTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`DataFrameQuantitativeTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GRangesQuantitativeTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`UCSCBedGraphQuantitativeTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`VariantTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GenomicAlignmentTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`RemoteAlignmentTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`CramTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`BedpeInteractionsTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GFF3Track`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`Track-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`igvAnnotationTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`DataFrameAnnotationTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GRangesAnnotationTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`UCSCBedAnnotationTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`QuantitativeTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`DataFrameQuantitativeTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GRangesQuantitativeTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`UCSCBedGraphQuantitativeTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`VariantTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GenomicAlignmentTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`RemoteAlignmentTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`CramTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`BedpeInteractionsTrack-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  [`GFF3Track-class`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)
  : Track classes re-exported from igvShiny
- [`GWASTableTrack()`](https://gladkia.github.io/igvR/reference/GWASTableTrack-class.md)
  : Constructor for GWASTableTrack
- [`GWASUrlTrack()`](https://gladkia.github.io/igvR/reference/GWASUrlTrack-class.md)
  : Constructor for GWASUrlTrack
- [`GWASTrack()`](https://gladkia.github.io/igvR/reference/GWASTrack.md)
  : Deprecated alias for GWASTableTrack
- [`displayTrack(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/displayTrack.md)
  : display the specified track in igv
- [`getTrackNames(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/getTrackNames.md)
  : Get the names of all the tracks currently displayed in igv
- [`removeTracksByName(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/removeTracksByName.md)
  : Remove named tracks
- [`setTrackHeight(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/setTrackHeight.md)
  : Set the height of a named track
- [`showTrackLabels(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/showTrackLabels.md)
  : Hide or show igv track labels
- [`trackInfo`](https://gladkia.github.io/igvR/reference/trackInfo.md) :
  Basic facts about a track (from igvShiny)
- [`trackSize(`*`<GWASTableTrack>`*`)`](https://gladkia.github.io/igvR/reference/trackSize-GWASTableTrack-method.md)
  : Retrieve the size of the GWASTableTrack
- [`trackSize(`*`<GWASUrlTrack>`*`)`](https://gladkia.github.io/igvR/reference/trackSize-GWASUrlTrack-method.md)
  : Retrieve the size of the GWASUrlTrack

## Interaction and export

- [`setTrackClickFunction(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/setTrackClickFunction.md)
  : Specify (supply) the javascript function run on track click event
- [`enableMotifLogoPopups(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/enableMotifLogoPopups.md)
  : turn motif logo popups on or off
- [`saveToSVG(`*`<igvR>`*`)`](https://gladkia.github.io/igvR/reference/saveToSVG.md)
  : Get entire igv browser image in svg

## Utilities

- [`url.exists()`](https://gladkia.github.io/igvR/reference/url.exists.md)
  : url.exists
