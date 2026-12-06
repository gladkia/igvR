#' @import httr
#'
#' @title url.exists
#'
#' @description a helper function for mostly internal use, tests for availability of a url,
#'              modeled after file.exists
#'
#' @rdname url.exists
#' @aliases url.exists
#'
#' @param url character the http address to test
#'
#' @return logical TRUE or FALSE
#' @examples
#' if (interactive()) url.exists("https://igv.org")
#'
#' @export
url.exists <- function(url) {
  stopifnot(is.character(url), length(url) == 1L)
  # httr::HEAD raises an error when the host cannot be reached (e.g. offline);
  # report the url as unavailable instead, like file.exists does
  response <- tryCatch(
    tolower(httr::http_status(httr::HEAD(url))$category),
    error = function(e) "failure"
  )
  return(response == "success")

} # url.exists
#----------------------------------------------------------------------------------------------------
#' @title currently.supported.stock.genomes
#' @description a helper function for mostly internal use, obtains the genome codes (e.g. 'hg38')
#'       supported by igv.js
#'
#' @rdname currently.supported.stock.genomes
#' @aliases currently.supported.stock.genomes
#'
#' @param test logical
#' @return an list of short genome codes, e.g., "hg38", "dm6", "tair10"
#' @examples
#' # test = TRUE: the built-in list, no network access
#' currently.supported.stock.genomes(test = TRUE)
#' @export
#'
currently.supported.stock.genomes <- function(test = FALSE) {
  basic.offerings <- c("hg38",
                       "hg19",
                       "mm10",
                       "tair10",
                       "rhos",
                       "custom",
                       "dm6",
                       "sacCer3")
  if (test)
    return(basic.offerings)

  current.genomes.file <- "https://igv.org/genomes/genomes.json"

  if (!url.exists(current.genomes.file))
    return(basic.offerings)

  current.genomes.raw <- readLines(current.genomes.file, warn = FALSE, skipNul = TRUE)
  tbl.genomes <- fromJSON(current.genomes.raw)
  tbl.genomes$id

} # currently.supported.stock.genomes
#----------------------------------------------------------------------------------------------------
# M2: igvR re-exports igvShiny's parseAndValidateGenomeSpec instead of its own
# copy, which had drifted (stock list without igv.js 3.x's genomes3.json
# registry, url.exists instead of httr::http_error). Re-exported, not
# re-defined, so library(igvShiny) after library(igvR) masks nothing.
#' @importFrom igvShiny parseAndValidateGenomeSpec
#' @rawNamespace export(parseAndValidateGenomeSpec)
#' @name parseAndValidateGenomeSpec
#' @rdname parseAndValidateGenomeSpec
#' @title Validate a genome specification (from igvShiny)
#' @description \code{parseAndValidateGenomeSpec} is igvShiny's function,
#' re-exported by igvR: it checks a stock genome name, or a custom genome's
#' fasta, index and optional annotation (local files or URLs), and returns the
#' genome options list igvShiny and igvR's widget transport use.
#' @return a list of genome options, with \code{validated = TRUE}
#' @seealso \code{\link[igvShiny]{parseAndValidateGenomeSpec}} for the
#' arguments; \code{\link[igvShiny]{get_css_genomes}} for the stock genome names
#' it accepts (\code{currently.supported.stock.genomes()} is the list for the
#' default BrowserViz transport and can name genomes this function rejects)
#' @examples
#' dir <- system.file(package = "igvR", "extdata", "sarsGenome")
#' fasta <- file.path(dir, "Sars_cov_2.ASM985889v3.dna.toplevel.fa")
#' spec <- parseAndValidateGenomeSpec(genomeName = "SARS-CoV-2",
#'                                    initialLocus = "all",
#'                                    stockGenome = FALSE,
#'                                    dataMode = "localFiles",
#'                                    fasta = fasta,
#'                                    fastaIndex = paste0(fasta, ".fai"))
#' spec$validated
NULL
#----------------------------------------------------------------------------------------------------
