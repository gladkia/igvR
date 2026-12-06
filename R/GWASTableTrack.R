# M2 stage 4 (GWAS step 1 of 2): igvR's former GWASTrack class and
# constructor are now GWASTableTrack, re-based on igvShiny's Track
# (through QuantitativeTrack). GWASTrack() stays for one release as a
# deprecated alias (below). igvShiny's own, unrelated GWASTrack class is
# NOT re-exported by igvR in this stage.

#' @name GWASTableTrack-class
#' @rdname GWASTableTrack-class
#' @exportClass GWASTableTrack
.GWASTableTrack <- setClass(
  "GWASTableTrack",
  contains = "QuantitativeTrack",
  slots = c(
    coreObject = "data.frame",
    chrom.col = "numeric",
    pos.col = "numeric",
    pval.col = "numeric",
    colorTable = "list"
  )
)

#----------------------------------------------------------------------------------------------------
#' Constructor for GWASTableTrack
#'
#' \code{GWASTableTrack} creates an \code{IGV} manhattan track from a GWAS
#' data.frame. Formerly named \code{GWASTrack}; the old name remains for one
#' release as a deprecated alias.
#'
#' @name GWASTableTrack
#' @rdname GWASTableTrack-class
#'
#' @param trackName  A character string, used as track label by igv, we recommend unique names per track.
#' @param table data.frame of 6 or more columns
#' @param chrom.col numeric, the column number of the chromosome column
#' @param pos.col numeric, the column number of the position column
#' @param pval.col numeric, the column number of the GWAS pvalue colum
#' @param trackHeight track height, typically in range 20 (for annotations) and up to 1000 (for large sample vcf files)
#' @param visibilityWindow Maximum window size in base pairs for which indexed annotations
#'   or variants are displayed. Defaults: 1 MB for variants, whole chromosome for other
#'   track types.
#' @param colorTable a named list of CSS colors, by chromosome name - exact matches to
#'    the names in the GWAS table.
#' @param autoscale logical, controls how min and max of the y-axis are determined
#' @param min numeric when autoscale is FALSE, use this minimum y
#' @param max numeric when autoscale is FALSE, use this maximum y
#' @return A GWASTableTrack object
#'
#' @examples
#'
#' file <- system.file(package = "igvR", "extdata", "gwas-5k.tsv")
#'   tbl.gwas <- read.table(file, sep = "\t", header = TRUE, quote = "")
#'   dim(tbl.gwas)
#'   track <- GWASTableTrack("gwas 5k", tbl.gwas, chrom.col = 12, pos.col = 13, pval.col = 28)
#'
#'   if (interactive()) {
#'     igv <- igvR()
#'     setGenome(igv, "hg38")
#'     setBrowserWindowTitle(igv, "GWAS demo")
#'     displayTrack(igv, track)
#'     Sys.sleep(1) # pause before zooming in
#'     showGenomicRegion(igv, "chr6:32,240,829-32,929,353")
#'     }
#'
#' @export
#'
GWASTableTrack <- function(trackName,
                           table,
                           chrom.col,
                           pos.col,
                           pval.col,
                           colorTable = list(),
                           autoscale = TRUE,
                           min = 0,
                           max = 10,
                           trackHeight = 50,
                           visibilityWindow = 100000) {
  stopifnot(is.data.frame(table))
  if (length(colorTable) > 0) {
    chrom.colnames <- unique(table[, chrom.col])
    color.colnames <- names(colorTable)
    unassigned.chroms <- setdiff(chrom.colnames, color.colnames)
    if (length(unassigned.chroms) > 0) {
      msg <- sprintf(
        "one or more chromsomes missing from colorTable: %s",
        toString(unassigned.chroms)
      )
      stop(msg)
    } # if unassigned
  } # if colorTable

  obj <- .GWASTableTrack(
    QuantitativeTrack(
      trackName,
      fileFormat = "gwas",
      sourceType = "file",
      table,
      trackHeight = trackHeight,
      autoscale = autoscale,
      min = min,
      max = max,
      visibilityWindow = visibilityWindow
    ),
    coreObject = table,
    chrom.col = chrom.col,
    pos.col = pos.col,
    pval.col = pval.col,
    colorTable = colorTable
  )

  obj@trackType <- "gwas"
  obj@fileFormat <- "gwas"

  obj

} # GWASTableTrack
#----------------------------------------------------------------------------------------------------
#' Deprecated alias for GWASTableTrack
#'
#' \code{GWASTrack()} was renamed to \code{\link{GWASTableTrack}()} when the
#' track classes moved to igvShiny (which has its own, different GWASTrack
#' class). The old name stays for one release: it warns and returns a
#' \code{GWASTableTrack}. Arguments are unchanged.
#'
#' @param trackName  A character string, used as track label by igv.
#' @param table data.frame of 6 or more columns
#' @param chrom.col numeric, the column number of the chromosome column
#' @param pos.col numeric, the column number of the position column
#' @param pval.col numeric, the column number of the GWAS pvalue column
#' @param colorTable a named list of CSS colors, by chromosome name
#' @param autoscale logical, controls how min and max of the y-axis are determined
#' @param min numeric when autoscale is FALSE, use this minimum y
#' @param max numeric when autoscale is FALSE, use this maximum y
#' @param trackHeight track height in pixels
#' @param visibilityWindow maximum window size in base pairs for which data is displayed
#'
#' @return A GWASTableTrack object
#'
#' @examples
#' tbl <- data.frame(chrom = c("1", "2"), pos = c(1000, 2000),
#'                   pval = c(0.01, 0.5), stringsAsFactors = FALSE)
#' track <- suppressWarnings(GWASTrack("gwas", tbl,
#'                                     chrom.col = 1, pos.col = 2, pval.col = 3))
#'
#' @export
GWASTrack <- function(trackName,
                      table,
                      chrom.col,
                      pos.col,
                      pval.col,
                      colorTable = list(),
                      autoscale = TRUE,
                      min = 0,
                      max = 10,
                      trackHeight = 50,
                      visibilityWindow = 100000) {
  .Deprecated("GWASTableTrack")
  GWASTableTrack(trackName = trackName,
                 table = table,
                 chrom.col = chrom.col,
                 pos.col = pos.col,
                 pval.col = pval.col,
                 colorTable = colorTable,
                 autoscale = autoscale,
                 min = min,
                 max = max,
                 trackHeight = trackHeight,
                 visibilityWindow = visibilityWindow)
} # GWASTrack (deprecated alias)
#----------------------------------------------------------------------------------------------------
#' Retrieve the size of the GWASTableTrack
#'
#' @param obj An object of class GWASTableTrack
#' @return The number of rows of the GWAS table
#'
#' @importFrom igvShiny trackSize
#' @export
#'
setMethod("trackSize", "GWASTableTrack", function(obj) {
  NROW(obj@coreObject)
})
#----------------------------------------------------------------------------------------------------
