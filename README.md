# igvR

<!-- badges: start -->
[![Bioconductor build](https://bioconductor.org/shields/build/release/bioc/igvR.svg)](https://bioconductor.org/packages/release/bioc/html/igvR.html)
[![R-CMD-check (BiocCheck)](https://github.com/gladkia/igvR/actions/workflows/check-bioc.yml/badge.svg)](https://github.com/gladkia/igvR/actions/workflows/check-bioc.yml)
[![Bioconductor downloads](https://bioconductor.org/shields/downloads/release/igvR.svg)](https://bioconductor.org/packages/stats/bioc/igvR/)
<!-- badges: end -->

Drive [igv.js](https://github.com/igvteam/igv.js), the Integrative Genomics
Viewer, from the R console. igvR opens the
[igvShiny](https://github.com/gladkia/igvShiny) genome browser widget in the
RStudio/Positron Viewer or your web browser and talks to it over a local
WebSocket: you call R functions, the browser updates, and you can still click,
drag and zoom in it by hand.

Use igvR for interactive exploration from a script or the console. To embed the
same browser in a Shiny app, use igvShiny directly.

## Demo

igvR driven from a live R session: the console on the left, the igv.js
browser on the right.

https://github.com/user-attachments/assets/0415f5c5-22c3-4b21-80e9-81d5a0d508e1

## Installation

Release version from [Bioconductor](https://bioconductor.org/packages/igvR):

```r
if (!requireNamespace("BiocManager", quietly = TRUE))
    install.packages("BiocManager")
BiocManager::install("igvR")
```

Development version from GitHub (needs igvShiny 1.11.18 or later):

```r
BiocManager::install(c("gladkia/igvShiny", "gladkia/igvR"))
```

## Quick start

```r
library(igvR)

igv <- igvR()                       # opens the browser in the Viewer
setGenome(igv, "hg38")
showGenomicRegion(igv, "MYC")

loc <- getGenomicRegion(igv)
tbl <- data.frame(chrom = loc$chrom, start = loc$start + 2000,
                  end = loc$end - 2000, name = "example")
displayTrack(igv, DataFrameAnnotationTrack("my regions", tbl, color = "random"))

zoomOut(igv)
getTrackNames(igv)
saveToSVG(igv, "myc.svg")
```

## Features

- **Genomes:** stock genomes (`getSupportedGenomes()`) or your own fasta,
  index and annotation (`setCustomGenome()`)
- **Annotation tracks** from data.frames, `GRanges`, GFF3 and UCSC BED
- **Quantitative tracks** (bedGraph-like) from data.frames, `GRanges` and UCSC
  bedGraph, with autoscale or a fixed range
- **Alignments:** `GAlignments` objects, remote BAM and CRAM
- **Variants:** `VCF` objects from VariantAnnotation, or the url of a vcf file and its index
- **GWAS** tracks from tables or URLs, and **BEDPE** interaction tracks
- **Navigation and layout:** `showGenomicRegion()`, `zoomIn()`/`zoomOut()`,
  `setTrackHeight()`, `showTrackLabels()`, `removeTracksByName()`
- **Interaction:** your own popup on track click (`setTrackClickFunction()`),
  SVG export (`saveToSVG()`)

## Documentation

- 📦 Reference & articles: <https://gladkia.github.io/igvR/>
- 📖 Vignettes: `browseVignettes("igvR")`; start with
  *Introduction: a simple demo*
- 🐛 Issues / feature requests: <https://github.com/gladkia/igvR/issues>

## Acknowledgements

igvR was written by Paul Shannon. We are grateful to Jim Robinson, Helga
Thorvaldsdóttir, Douglass Turner and colleagues for igv.js and for their
responsiveness to every request and question.

## Contributing

Contributions are welcome. Please open an issue or a pull request. The package
follows Bioconductor coding and review standards.
