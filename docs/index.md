# igvR

Drive [igv.js](https://github.com/igvteam/igv.js), the Integrative
Genomics Viewer, from the R console. igvR opens the
[igvShiny](https://github.com/gladkia/igvShiny) genome browser widget in
the RStudio/Positron Viewer or your web browser and talks to it over a
local WebSocket: you call R functions, the browser updates, and you can
still click, drag and zoom in it by hand.

Use igvR for interactive exploration from a script or the console. To
embed the same browser in a Shiny app, use igvShiny directly.

## Demo

igvR driven from a live R session: the console on the left, the igv.js
browser on the right.

<https://github.com/user-attachments/assets/0415f5c5-22c3-4b21-80e9-81d5a0d508e1>

## Installation

Release version from
[Bioconductor](https://bioconductor.org/packages/igvR):

\
`if`` ``(``!`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"BiocManager"``, quietly ``=`` ``TRUE``)``)`\
`    `[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"BiocManager"``)`\
`BiocManager``::`[`install`](https://bioconductor.github.io/BiocManager/reference/install.html)`(``"igvR"``)`

Development version from GitHub (needs igvShiny 1.11.19 or later):

\
`BiocManager``::`[`install`](https://bioconductor.github.io/BiocManager/reference/install.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"gladkia/igvShiny"``, ``"gladkia/igvR"``)``)`

## Quick start

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`igvR`](https://gladkia.github.io/igvR/)`)`\
\
`igv`` ``<-`` `[`igvR`](https://gladkia.github.io/igvR/reference/igvR-class.md)`(``)``                       ``# opens the browser in the Viewer`\
[`setGenome`](https://gladkia.github.io/igvR/reference/setGenome.md)`(``igv``, ``"hg38"``)`\
[`showGenomicRegion`](https://gladkia.github.io/igvR/reference/showGenomicRegion.md)`(``igv``, ``"MYC"``)`\
\
`loc`` ``<-`` `[`getGenomicRegion`](https://gladkia.github.io/igvR/reference/getGenomicRegion.md)`(``igv``)`\
`tbl`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``chrom ``=`` ``loc``$``chrom``, start ``=`` ``loc``$``start`` ``+`` ``2000``,`\
`                  end ``=`` ``loc``$``end`` ``-`` ``2000``, name ``=`` ``"example"``)`\
[`displayTrack`](https://gladkia.github.io/igvR/reference/displayTrack.md)`(``igv``, `[`DataFrameAnnotationTrack`](https://gladkia.github.io/igvR/reference/igvR-track-classes.md)`(``"my regions"``, ``tbl``, color ``=`` ``"random"``)``)`\
\
[`zoomOut`](https://gladkia.github.io/igvR/reference/zoomOut.md)`(``igv``)`\
[`getTrackNames`](https://gladkia.github.io/igvR/reference/getTrackNames.md)`(``igv``)`\
[`saveToSVG`](https://gladkia.github.io/igvR/reference/saveToSVG.md)`(``igv``, ``"myc.svg"``)`

## Features

- **Genomes:** stock genomes
  ([`getSupportedGenomes()`](https://gladkia.github.io/igvR/reference/getSupportedGenomes.md))
  or your own fasta, index and annotation
  ([`setCustomGenome()`](https://gladkia.github.io/igvR/reference/setCustomGenome.md))
- **Annotation tracks** from data.frames, `GRanges`, GFF3 and UCSC BED
- **Quantitative tracks** (bedGraph-like) from data.frames, `GRanges`
  and UCSC bedGraph, with autoscale or a fixed range
- **Alignments:** `GAlignments` objects, remote BAM and CRAM
- **Variants:** `VCF` objects from VariantAnnotation, or the url of a
  vcf file and its index
- **GWAS** tracks from tables or URLs, and **BEDPE** interaction tracks
- **Navigation and layout:**
  [`showGenomicRegion()`](https://gladkia.github.io/igvR/reference/showGenomicRegion.md),
  [`zoomIn()`](https://gladkia.github.io/igvR/reference/zoomIn.md)/[`zoomOut()`](https://gladkia.github.io/igvR/reference/zoomOut.md),
  [`setTrackHeight()`](https://gladkia.github.io/igvR/reference/setTrackHeight.md),
  [`showTrackLabels()`](https://gladkia.github.io/igvR/reference/showTrackLabels.md),
  [`removeTracksByName()`](https://gladkia.github.io/igvR/reference/removeTracksByName.md)
- **Interaction:** your own popup on track click
  ([`setTrackClickFunction()`](https://gladkia.github.io/igvR/reference/setTrackClickFunction.md)),
  SVG export
  ([`saveToSVG()`](https://gladkia.github.io/igvR/reference/saveToSVG.md))

## Documentation

- 📦 Reference & articles: <https://gladkia.github.io/igvR/>
- 📖 Vignettes: `browseVignettes("igvR")`; start with *Introduction: a
  simple demo*
- 🐛 Issues / feature requests: <https://github.com/gladkia/igvR/issues>

## Acknowledgements

igvR was written by Paul Shannon. We are grateful to Jim Robinson, Helga
Thorvaldsdóttir, Douglass Turner and colleagues for igv.js and for their
responsiveness to every request and question.

## Contributing

Contributions are welcome. Please open an issue or a pull request. The
package follows Bioconductor coding and review standards.
