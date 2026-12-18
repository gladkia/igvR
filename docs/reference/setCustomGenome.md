# Specify the reference genome you wish to use, via full specification of all urls

Specify the reference genome you wish to use, via full specification of
all urls

## Usage

``` r
# S4 method for class 'igvR'
setCustomGenome(
  obj,
  id,
  genomeName,
  fastaURL,
  fastaIndexURL,
  chromosomeAliasURL = NA,
  cytobandURL = NA,
  geneAnnotationName = NA,
  geneAnnotationURL = NA,
  geneAnnotationTrackHeight = 200,
  geneAnnotationTrackColor = "darkblue",
  initialLocus = "all",
  visibilityWindow = 1e+06
)
```

## Arguments

- obj:

  An object of class igvR

- id:

  character string, a short name, displayed in the browser, e.g.,
  "hg38", "tair10".

- genomeName:

  character string, possibly longer, more descirptive then the id, e.g.,
  "Human (GRCh38/hg38)"

- fastaURL:

  character string,
  e.g."https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa"

- fastaIndexURL:

  character string, e.g.
  "https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa.fai"

- chromosomeAliasURL:

  character string, default NA, a tab-delimited file supporting multiple
  equivalent chromosome names. see details

- cytobandURL:

  character string, default NA, a cytoband ideogram file in UCSC format.
  Not supported on the widget transport: any value other than NA is an
  error (see details)

- geneAnnotationName:

  character string, e.g. "Refseq Genes", default NA

- geneAnnotationURL:

  character string, URL or local path of a GFF3 file (igvShiny loads the
  annotation as GFF3), default NA. Same kind as fastaURL: an http(s) URL
  with remote fasta files, a local path with local ones

- geneAnnotationTrackHeight:

  numeric, pixels, e.g. 500. default 200

- geneAnnotationTrackColor:

  character string, any legal CSS color, default "darkblue"

- initialLocus:

  character string, e.g. "chr5:88,621,308-89,001,037" or "MEF2C"

- visibilityWindow:

  numeric, number of bases over which to display features, default
  1000000

## Value

An empty string, an error message if any of the urls could not be
reached

## Details

The genome is specified through
[`igvShiny::parseAndValidateGenomeSpec()`](https://gladkia.github.io/igvShiny/reference/parseAndValidateGenomeSpec.html):
remote URLs stay remote, local files are served from the object's own
tracks directory. The widget is re-rendered as in
[`setGenome`](https://gladkia.github.io/igvR/reference/setGenome.md):
the open tab moves to a new transport, the wait is bounded by
`getOption("igvR.timeout", 30)`, and a switch that fails after the tab
has moved returns it to the old genome without its tracks and locus.
Arguments igvShiny's spec has no place for (chromosomeAliasURL,
cytobandURL, geneAnnotationName, non-default
geneAnnotationTrackHeight/Color, non-default visibilityWindow) raise an
error instead of being silently ignored. igvShiny also keeps a copy of
local genome files in its shared tracks directory; a failed re-render
does not remove it.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setCustomGenome(igv,
                   id = "hg38",
                   genomeName = "Human (GRCh38/hg38)",
                   fastaURL = "https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa",
                   fastaIndexURL = "https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa.fai",
                   initialLocus = "chr5:88,621,308-89,001,037")
   }
```
