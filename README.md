
# igvR
igvR is an R package providing interactive connections to
[igv.js](https://github.com/igvteam/igv.js/tree/master) 
(the Integrative Genomics Viewer) running in a web browser.


![alttag](https://gladkia.github.io/igvR/articles/images/ctcfBam-07.png)
I am grateful to Jim Robinson, Helga Thorvaldsdóttir, Douglass Turner and
colleagues for their fine work in igv.js, and their unfailing 
responsiveness to all requests and questions.


igvR renders the htmlwidget of the Bioconductor R package
[igvShiny](https://github.com/gladkia/igvShiny) in the RStudio/Positron
Viewer or your default browser, driven from the R console over a local
WebSocket.  It offers easy interactive visual exploration of
genomic data from R, including

  -   Bed (annotation) and BedGraph (quantitative)
tracks can be created out of **_R_** data.frames and GenomicRanges
objects.  
   - Aligment data from bam files via GAlignments objects offered by
     the GenomicAlignments class
   - variant data from VCF files via VCF objects offered by the
     VariantAnnotation class.
   - GWAS
   - any tabular data with genomic coordinates and a bed-like format
   
This work is motivated by our belief that contemporary web browsers,
supporting HTML5 and Canvas, and running increasingly powerful
Javascript libraries (Three.js,  d3, igv.js and cytoscape.js) have become
the best setting in which to develop interactive graphics for
exploratory data analysis.

## Demo

igvR driven from a live R session: the console on the left, the igv.js
browser on the right.

https://github.com/user-attachments/assets/0415f5c5-22c3-4b21-80e9-81d5a0d508e1

This package has a first cousin,
[igvShiny](https://github.com/gladkia/igvShiny).  
RStudio may at some point release a version of Shiny which, when launched, leaves the R console open
for interactive commands.  When that feature is available, I will
merge igvR and igvShiny.

The package is fully documented
[here](https://gladkia.github.io/igvR/index.html), with full function reference and
many examples in vignettes (see the **Articles** menu).
