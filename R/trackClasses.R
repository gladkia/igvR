# M2 stage 4: igvR's Track classes now come from igvShiny.
# The duplicate sources (R/Track.R, R/igvAnnotationTrack.R and R/*Track.R
# for every class igvShiny has) were deleted; the classes, constructors
# and the trackInfo/trackSize generics + methods are imported and
# re-exported here, so library(igvR) keeps the same track API.
# igvR-only classes (GWASTableTrack, GWASUrlTrack) extend igvShiny's
# Track through QuantitativeTrack (see R/GWASTableTrack.R, R/GWASUrlTrack.R).
#
# Re-export rule (same as stage 3b's navigation generics): importFrom
# makes the constructors available in igvR's namespace, @export
# re-exports them. The S4 class DEFINITIONS travel with
# importClassesFrom (@importClassesFrom): a plain importFrom copies only
# the constructor function, and exportClasses would then fail with
# "classes specified for export but not defined".
#
#' @importFrom igvShiny Track igvAnnotationTrack
#'   DataFrameAnnotationTrack GRangesAnnotationTrack UCSCBedAnnotationTrack
#'   QuantitativeTrack DataFrameQuantitativeTrack GRangesQuantitativeTrack
#'   UCSCBedGraphQuantitativeTrack VariantTrack GenomicAlignmentTrack
#'   RemoteAlignmentTrack CramTrack BedpeInteractionsTrack GFF3Track
#' @importClassesFrom igvShiny Track igvAnnotationTrack DataFrameAnnotationTrack
#' @importClassesFrom igvShiny GRangesAnnotationTrack UCSCBedAnnotationTrack QuantitativeTrack
#' @importClassesFrom igvShiny DataFrameQuantitativeTrack GRangesQuantitativeTrack
#' @importClassesFrom igvShiny UCSCBedGraphQuantitativeTrack VariantTrack GenomicAlignmentTrack
#' @importClassesFrom igvShiny RemoteAlignmentTrack CramTrack BedpeInteractionsTrack GFF3Track
#' @export Track igvAnnotationTrack DataFrameAnnotationTrack GRangesAnnotationTrack
#' @export UCSCBedAnnotationTrack QuantitativeTrack DataFrameQuantitativeTrack
#' @export GRangesQuantitativeTrack UCSCBedGraphQuantitativeTrack VariantTrack GenomicAlignmentTrack
#' @export RemoteAlignmentTrack CramTrack BedpeInteractionsTrack GFF3Track
# The Track class itself is not re-exported: rtracklayer (imported) also
# defines a class "Track", and exportClasses(Track) makes loadNamespace look
# it up by name and print "Found more than one class" at every load (an
# R CMD check NOTE). The Track() constructor is exported; the class is
# igvShiny::Track.
#' @exportClass igvAnnotationTrack DataFrameAnnotationTrack GRangesAnnotationTrack
#' @exportClass UCSCBedAnnotationTrack QuantitativeTrack DataFrameQuantitativeTrack
#' @exportClass GRangesQuantitativeTrack UCSCBedGraphQuantitativeTrack VariantTrack
#' @exportClass GenomicAlignmentTrack RemoteAlignmentTrack CramTrack BedpeInteractionsTrack
#' @exportClass GFF3Track
#' @name igvR-track-classes
#' @rdname igvR-track-classes
#' @aliases Track igvAnnotationTrack DataFrameAnnotationTrack GRangesAnnotationTrack
#' @aliases UCSCBedAnnotationTrack QuantitativeTrack DataFrameQuantitativeTrack
#' @aliases GRangesQuantitativeTrack UCSCBedGraphQuantitativeTrack VariantTrack
#' @aliases GenomicAlignmentTrack RemoteAlignmentTrack CramTrack BedpeInteractionsTrack GFF3Track
#' @aliases Track-class igvAnnotationTrack-class DataFrameAnnotationTrack-class
#' @aliases GRangesAnnotationTrack-class UCSCBedAnnotationTrack-class QuantitativeTrack-class
#' @aliases DataFrameQuantitativeTrack-class GRangesQuantitativeTrack-class
#' @aliases UCSCBedGraphQuantitativeTrack-class VariantTrack-class GenomicAlignmentTrack-class
#' @aliases RemoteAlignmentTrack-class CramTrack-class BedpeInteractionsTrack-class GFF3Track-class
#' @title Track classes re-exported from igvShiny
#' @description The track classes, their constructors and
#' \code{trackInfo}/\code{trackSize} are igvShiny's (>= 1.9.52), re-exported
#' unchanged so \code{library(igvR)} provides the same track API as before.
#' Objects built by these constructors are igvShiny objects
#' (\code{attr(class(x), "package") == "igvShiny"}); igvR's widget transport
#' accepts them. See the igvShiny documentation of each constructor for
#' arguments and defaults; NEWS for 1.35.10 lists the behaviour differences
#' from igvR's former own implementations.
#' @seealso \code{igvShiny::Track}, \code{igvShiny::loadTrack}
#' @examples
#' tbl <- data.frame(chrom = "chr5", start = 88883100, end = 88883150,
#'                   name = "a", stringsAsFactors = FALSE)
#' track <- DataFrameAnnotationTrack("demo", tbl, color = "blue")
#' is(track, "DataFrameAnnotationTrack")
#' trackInfo(track)
NULL

# trackInfo/trackSize: igvShiny's S4 generics and their Track methods,
# re-exported like stage 3b's navigation generics. A plain export() (not
# exportMethods): the methods live in igvShiny; igvR adds methods only
# for its own GWAS classes (exportMethods(trackSize) comes from those).
#' @importFrom igvShiny trackInfo trackSize
#' @rawNamespace export(trackInfo)
#' @rawNamespace export(trackSize)
#' @name trackInfo
#' @rdname trackInfo
#' @title Basic facts about a track (from igvShiny)
#' @description \code{trackInfo} and \code{trackSize} are igvShiny's S4
#' generics, re-exported by igvR. \code{trackInfo} returns a list with
#' trackType, fileFormat, source and class; \code{trackSize} the number of
#' features (NA when the track holds no data of its own).
#' @param obj An object of base class Track
#' @return \code{trackInfo}: a list with four fields. \code{trackSize}: the
#' number of features, or NA.
#' @examples
#' tbl <- data.frame(chrom = "chr1", start = 100, end = 200,
#'                   stringsAsFactors = FALSE)
#' track <- DataFrameAnnotationTrack("demo", tbl)
#' trackInfo(track)
#' trackSize(track)
NULL
