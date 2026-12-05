#' @importFrom methods new is callNextMethod
#' @import BiocGenerics
#' @import httpuv
#' @import BrowserViz
#' @import GenomicRanges
#' @import rtracklayer
#' @import VariantAnnotation
#' @importFrom utils write.table
#' @importFrom grDevices dev.off png col2rgb rgb
#'
#' @name igvR-class
#' @rdname igvR-class
#' @exportClass igvR

.igvR <- setClass(
  "igvR",
  representation = representation(widgetTransport = "environment"),
  contains = "BrowserViz",
  prototype = prototype(uri = "http://localhost", 9000,
                        widgetTransport = new.env(parent = emptyenv()))
)


#----------------------------------------------------------------------------------------------------
igvBrowserFile <- NULL

.onLoad <- function(...) {
  igvBrowserFile <<- system.file(package = "igvR", "browserCode", "dist", "igvApp.html") #nolint
}

#----------------------------------------------------------------------------------------------------
# M2 stage 2: internal transport selection. "browserviz" (default) keeps
# the BrowserViz path exactly as before; "widget" starts the stage 1
# igvShiny-widget transport instead. Internal option, not user-facing API.
.transportChoice <- function() {
  choice <- getOption("igvR.transport", "browserviz")
  if (!is.character(choice) || length(choice) != 1L ||
      !choice %in% c("browserviz", "widget"))
    stop("option 'igvR.transport' must be \"browserviz\" or \"widget\"")
  choice
} # .transportChoice

# the widget transport handle of an igvR object, or NULL on the default
# BrowserViz path. A CLOSED handle is still returned: the object was
# created on the widget path and must never fall back to BrowserViz
# dispatch (there is no BrowserViz connection to fall back to).
.widgetTransport <- function(obj) {
  obj@widgetTransport$transport
} # .widgetTransport

# the live (open) widget transport, or NULL
.widgetTransportOpen <- function(obj) {
  tr <- .widgetTransport(obj)
  if (is.null(tr) || isTRUE(tr$closed)) NULL else tr
} # .widgetTransportOpen

# widget path of the constructor: no BrowserViz server, no browserFile.
# The genome is igv.js's default ("hg38") until stage 3 delegates
# setGenome/setCustomGenome; local genome files, when given, are handed
# to the transport, which serves them from its own tracks directory.
.igvRWidget <- function(title, quiet, genomeOptions = NULL) {
  if (is.null(genomeOptions))
    genomeOptions <- parseAndValidateGenomeSpec("hg38", initialLocus = "all")
  # open = TRUE: .startTransport opens getOption("viewer", utils::browseURL)
  # and closes the server again if the viewer throws.
  tr <- .startTransport(genomeOptions, id = "igvR", title = title, open = TRUE)
  env <- new.env(parent = emptyenv())
  env$transport <- tr
  env$response <- NULL
  env$counter <- 0L
  # an .igvR object without a BrowserViz connection: only the new slot
  # carries state; the inherited BrowserViz methods are never dispatched
  # (send / browserResponseReady / service / ... below branch on it).
  .igvR(uri = tr$url, port = tr$port, quiet = quiet, widgetTransport = env)
} # .igvRWidget

#----------------------------------------------------------------------------------------------------
# widget-path replies: the shim answers a request by posting an input
# named browserResponse.<id>. .waitForInput pumps httpuv (with a timeout,
# R1) until it arrives; the value is cached as the current browser
# response, so browserResponseReady()/getBrowserResponse() see it too.
.widgetRequest <- function(obj, cmd, payload) {
  tr <- .widgetTransportOpen(obj)
  if (is.null(tr))
    stop("the widget transport is closed")
  env <- obj@widgetTransport
  env$counter <- env$counter + 1L
  id <- as.character(env$counter)
  env$response <- NULL
  env$pendingId <- id
  tr$session$sendCustomMessage("igvR",
                               list(cmd = cmd, id = id, payload = payload))
  env$response <- .waitForInput(tr, paste0("browserResponse.", id))
  env$pendingId <- NULL
  invisible(env$response)
} # .widgetRequest

#----------------------------------------------------------------------------------------------------
#nolint start
setGeneric("ping", signature = "obj", function(obj, msecDelay = 0) standardGeneric("ping"))
setGeneric("setGenome", signature = "obj", function(obj, genomeName) standardGeneric("setGenome"))
setGeneric("setCustomGenome", signature = "obj", function(obj,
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
                                                          visibilityWindow = 1000000)
           standardGeneric("setCustomGenome"))
setGeneric("getSupportedGenomes", signature = "obj", function(obj)
  standardGeneric("getSupportedGenomes"))
setGeneric("getGenomicRegion", signature = "obj", function(obj)
  standardGeneric("getGenomicRegion"))
setGeneric("showGenomicRegion", signature = "obj", function(obj, region)
  standardGeneric("showGenomicRegion"))
setGeneric("zoomOut", signature = "obj", function(obj)
  standardGeneric("zoomOut"))
setGeneric("zoomIn", signature = "obj", function(obj)
  standardGeneric("zoomIn"))
setGeneric("setTrackClickFunction", signature = "obj", function(obj, javascriptFunction)
  standardGeneric("setTrackClickFunction"))
setGeneric("displayTrack", signature = "obj", function(obj, track, deleteTracksOfSameName = TRUE)
  standardGeneric("displayTrack"))
setGeneric("showTrackLabels", signature = "obj", function(obj, newState)
  standardGeneric("showTrackLabels"))
setGeneric("getTrackNames", signature = "obj", function(obj)
  standardGeneric("getTrackNames"))
setGeneric("removeTracksByName", signature = "obj", function(obj, trackNames)
  standardGeneric("removeTracksByName"))
setGeneric("setTrackHeight", signature = "obj", function(obj, trackName, newHeight)
  standardGeneric("setTrackHeight"))
setGeneric("saveToSVG", signature = "obj", function(obj, filename)
  standardGeneric("saveToSVG"))
setGeneric("enableMotifLogoPopups", signature = "obj", function(obj, status)
  standardGeneric("enableMotifLogoPopups"))
#nolint end
#----------------------------------------------------------------------------------------------------
setupMessageHandlers <- function() {
  addRMessageHandler("handleResponse", "handleResponse")

} # setupMessageHandlers
#----------------------------------------------------------------------------------------------------
#' Create an igvR object
#'
#' @description
#' The igvR class provides an R interface to igv.js, a rich, interactive, full-featured, javascript
#' browser-based genome browser.  One constructs an igvR instance on a specified port (default 9000),
#' the browser code is loaded, and a websocket connection openend.  After specifying the reference
#' genome, any number of genome tracks may be created, displayed, and navigated.
#'
#' @rdname igvR-class
#'
#' @param portRange The constructor looks for a free websocket port in this range.  15000:15100 by default
#' @param host character, often "localhost" but (as with RStudio Server deployment) can be a remote host
#' @param title Used for the web browser window, "igvR" by default
#' @param browserFile The full path to the bundled html, js and libraries, and css which constitute the browser app
#' @param quiet A logical variable controlling verbosity during execution
#'
#' @return An object of the igvR class
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR(title = "igv demo")
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'      #---------------------------------------------------------------
#'      # an easy transparent way to create a bed track
#'      #---------------------------------------------------------------
#'    base.loc <- 88883100
#'    tbl <- data.frame(chrom = rep("chr5", 3),
#'                      start = c(base.loc, base.loc + 100, base.loc + 250),
#'                      end = c(base.loc + 50, base.loc + 120, base.loc + 290),
#'                      name = c("a", "b", "c"),
#'                      score = runif(3),
#'                      strand = rep("*", 3),
#'                      stringsAsFactors = FALSE)
#'
#'    track <- DataFrameAnnotationTrack("dataframeTest", tbl, color = "red", displayMode = "EXPANDED")
#'    displayTrack(igv, track)
#'    showGenomicRegion(igv, sprintf("chr5:%d-%d", base.loc - 100, base.loc + 350))
#'    } # if interactive
#'
#' #---------------------------------------------------------------------------------------------------
igvR <- function(portRange = 15000:15100,
                 host = "localhost",
                 title = "igvR",
                 browserFile = igvBrowserFile,
                 quiet = TRUE) {
  .igvR.logState$quiet <- quiet

  # M2 stage 2: internal option igvR.transport selects the transport.
  # The default "browserviz" path below is unchanged.
  if (.transportChoice() == "widget")
    return(.igvRWidget(title, quiet))

  if (!quiet) {
    message(sprintf("want to load %s", igvBrowserFile))
  }

  obj <- .igvR(
    BrowserViz(
      host,
      portRange,
      title,
      browserFile = browserFile,
      quiet,
      httpQueryProcessingFunction = myQP
    )
  )
  setBrowserWindowTitle(obj, title)

  obj

} # igvR: constructor
#----------------------------------------------------------------------------------------------------
# M2 stage 2 dispatch. On the default BrowserViz path these methods
# forward to the inherited BrowserViz implementations unchanged; on the
# widget path they use the stage 1 transport (send queues/sends a frame
# over the shim WebSocket, responses arrive as inputs, service pumps
# httpuv). Track/genome methods still use the BrowserViz message
# protocol until stages 3-6 delegate them.
setMethod("send", "igvR", function(obj, msg) {
  if (is.null(.widgetTransport(obj)))
    return(callNextMethod())
  tr <- .widgetTransportOpen(obj)
  if (is.null(tr))
    stop("the widget transport is closed")
  env <- obj@widgetTransport
  env$response <- NULL
  env$counter <- env$counter + 1L
  env$pendingId <- as.character(env$counter)
  tr$session$sendCustomMessage("igvR",
                               list(cmd = msg$cmd, id = env$pendingId,
                                    payload = msg$payload))
  invisible(NULL)
}) # send

setMethod("browserResponseReady", "igvR", function(obj) {
  if (is.null(.widgetTransport(obj)))
    return(callNextMethod())
  env <- obj@widgetTransport
  # harvest a pending shim reply: the existing polling loops
  # (while (!browserResponseReady(obj)) service(100)) then work
  # unchanged on the widget path
  if (is.null(env$response) && !is.null(env$pendingId)) {
    tr <- .widgetTransportOpen(obj)
    name <- paste0("browserResponse.", env$pendingId)
    if (!is.null(tr) && exists(name, envir = tr$inputs, inherits = FALSE)) {
      env$response <- get(name, envir = tr$inputs)
      env$pendingId <- NULL
    }
  }
  !is.null(env$response)
}) # browserResponseReady

setMethod("getBrowserResponse", "igvR", function(obj) {
  if (is.null(.widgetTransport(obj)))
    return(callNextMethod())
  obj@widgetTransport$response
}) # getBrowserResponse

# service(): BrowserViz re-exports httpuv::service (an ordinary function,
# not an S4 generic), so the default path's service(100) calls are plain
# httpuv pumping. igvR defines a generic of the same name whose DEFAULT
# method is httpuv::service itself -- bare service(ms) calls behave
# exactly as today -- plus an igvR method that also harvests widget-path
# replies (browserResponse.<id> inputs posted by the shim).
setGeneric("service", signature = "obj",
           function(obj, timeoutMs = 100) standardGeneric("service"),
           useAsDefault = function(obj, timeoutMs = 100) {
             if (missing(obj))
               return(httpuv::service(timeoutMs))
             # non-igvR first argument: keep httpuv::service semantics
             # (its first argument is the timeout)
             httpuv::service(obj)
           })

setMethod("service", "igvR", function(obj, timeoutMs = 100) {
  httpuv::service(timeoutMs)
  env <- obj@widgetTransport
  if (!is.null(env$pendingId)) {
    tr <- .widgetTransportOpen(obj)
    name <- paste0("browserResponse.", env$pendingId)
    if (!is.null(tr) && exists(name, envir = tr$inputs, inherits = FALSE)) {
      env$response <- get(name, envir = tr$inputs)
      env$pendingId <- NULL
    }
  }
  invisible(TRUE)
}) # service

#----------------------------------------------------------------------------------------------------
#' Set the browser window (page) title
#'
#' @rdname setBrowserWindowTitle
#' @aliases setBrowserWindowTitle,igvR-method
#'
#' @description On the default BrowserViz transport this is the inherited
#' BrowserViz method, unchanged. On the widget transport
#' (\code{options(igvR.transport = "widget")}) the shim sets the page's
#' \code{document.title}.
#'
#' @param obj An object of class igvR
#' @param newTitle character string, the new window title
#'
#' @return An empty string (invisible), the browser's reply
#'
#' @export
setMethod("setBrowserWindowTitle", "igvR", function(obj, newTitle) {
  if (is.null(.widgetTransport(obj)))
    return(callNextMethod())
  invisible(.widgetRequest(obj, "setWindowTitle", list(title = newTitle)))
}) # setBrowserWindowTitle

#----------------------------------------------------------------------------------------------------
#' Close the igvR browser connection
#'
#' @rdname closeWebSocket
#' @aliases closeWebSocket,igvR-method
#'
#' @description On the default BrowserViz transport this is the inherited
#' BrowserViz method, unchanged. On the widget transport
#' (\code{options(igvR.transport = "widget")}) it stops the httpuv server,
#' closes the WebSocket and removes the object's site and tracks
#' directories. Calling it again is a no-op.
#'
#' @param obj An object of class igvR
#'
#' @return The igvR object (invisible)
#'
#' @export
setMethod("closeWebSocket", "igvR", function(obj) {
  tr <- obj@widgetTransport$transport
  if (is.null(tr))
    return(callNextMethod())
  tr$close()
  invisible(obj)
}) # closeWebSocket
#----------------------------------------------------------------------------------------------------
#' Test the connection between your R session and the webapp
#'
#' @rdname ping
#' @aliases ping
#'
#' @param obj An object of class igvR
#' @param msecDelay don't return until these many milliseconds have passed,  default 0
#'
#' @return "pong"
#'
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' the shim in the page answers the ping; the reply arrives as a
#' WebSocket input and the wait is bounded by \code{getOption("igvR.timeout", 30)}.
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    ping(igv)
#'    }
setMethod("ping", "igvR", function(obj, msecDelay = 0) {
  if (!is.null(.widgetTransport(obj)))
    return(.widgetRequest(obj, "ping", msecDelay))
  send(
    obj,
    list(
      cmd = "ping",
      callback = "handleResponse",
      status = "request",
      payload = msecDelay
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)
}) # ping

#----------------------------------------------------------------------------------------------------
#' Specify the reference genome, currently limited to hg38, hg19, mm10, tair10.
#'
#' @rdname setGenome
#' @aliases setGenome
#'
#' @param obj An object of class igvR
#' @param genomeName A character string, one of "hg38", "hg19", "mm10", "tair10"
#'
#' @return An empty string, an error message if the requested genome is not yet supported
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "mm10")
#'    }
#'
setMethod("setGenome", "igvR", function(obj, genomeName) {
  .log("igvR::setGenome")
  stopifnot(genomeName %in% getSupportedGenomes(obj))

  payload <- genomeName
  send(
    obj,
    list(
      cmd = "setGenome",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  invisible(getBrowserResponse(obj))

})

#----------------------------------------------------------------------------------------------------
#' Specify the reference genome you wish to use, via full specification of all urls
#'
#' @rdname setCustomGenome
#' @aliases setCustomGenome
#'
#' @param obj An object of class igvR
#' @param id character string, a short name, displayed in the browser, e.g., "hg38", "tair10".
#' @param genomeName character string, possibly longer, more descirptive then the id, e.g., "Human (GRCh38/hg38)"
#' @param fastaURL character string, e.g."https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa"
#' @param fastaIndexURL character string, e.g.
#'   "https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa.fai"
#' @param chromosomeAliasURL character string, default NA, a tab-delimited file supporting multiple
#'   equivalent chromosome names. see details
#' @param cytobandURL character string, default NA, a cytoband ideogram file in UCSC format, e.g.
#'   "https://s3.amazonaws.com/igv.broadinstitute.org/annotations/hg38/cytoBandIdeo.txt"
#' @param geneAnnotationName character string, e.g. "Refseq Genes", default NA
#' @param geneAnnotationURL character string, e.g.
#'   "https://s3.amazonaws.com/igv.org.genomes/hg38/refGene.txt.gz", default NA
#' @param geneAnnotationTrackHeight numeric, pixels, e.g. 500.  default 200
#' @param geneAnnotationTrackColor character string, any legal CSS color, default "darkblue"
#' @param initialLocus character string, e.g. "chr5:88,621,308-89,001,037" or "MEF2C"
#' @param visibilityWindow numeric, number of bases over which to display features, default 1000000
#'
#' @return An empty string, an error message if any of the urls could not be reached
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setCustomGenome(igv,
#'                    id = "hg38",
#'                    genomeName = "Human (GRCh38/hg38)",
#'                    fastaURL = "https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa",
#'                    fastaIndexURL = "https://s3.amazonaws.com/igv.broadinstitute.org/genomes/seq/hg38/hg38.fa.fai",
#'                    chromosomeAliasURL = NA,
#'                    cytobandURL = "https://s3.amazonaws.com/igv.broadinstitute.org/annotations/hg38/cytoBandIdeo.txt",
#'                    geneAnnotationName = "Refseq Genes",
#'                    geneAnnotationURL = "https://s3.amazonaws.com/igv.org.genomes/hg38/refGene.txt.gz",
#'                    geneAnnotationTrackHeight = 300,
#'                    geneAnnotationTrackColor = "darkgreen",
#'                    initialLocus = "chr5:88,621,308-89,001,037",
#'                    visibilityWindow = 5000000)
#'    }
#'
setMethod("setCustomGenome", "igvR", function(obj,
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
                                              visibilityWindow = 1000000) {
  .log("igvR::setCustomGenome")
  payload <- list(
    id = id,
    genomeName = genomeName,
    fastaURL = fastaURL,
    fastaIndexURL = fastaIndexURL,
    chromosomeAliasURL = chromosomeAliasURL,
    cytobandURL = cytobandURL,
    geneAnnotationName = geneAnnotationName,
    geneAnnotationURL = geneAnnotationURL,
    geneAnnotationTrackHeight = geneAnnotationTrackHeight,
    geneAnnotationTrackColor = geneAnnotationTrackColor,
    initialLocus = initialLocus,
    visibilityWindow = visibilityWindow
  )

  send(
    obj,
    list(
      cmd = "setCustomGenome",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  invisible(getBrowserResponse(obj))

})

#----------------------------------------------------------------------------------------------------
#' Get the shorthand codes (eg, "hg38") for the genomes currently supported by our use of igv.js
#'
#' @rdname getSupportedGenomes
#' @aliases getSupportedGenomes
#'
#' @param obj An object of class igvR
#'
#' @return A character vector, the short form names of the currently supported genomes
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    getSupportedGenomes(igv)
#'    }
#'
setMethod("getSupportedGenomes", "igvR", function(obj) {
  basic.offerings <- c("hg38",
                       "hg19",
                       "mm10",
                       "tair10",
                       "rhos",
                       "custom",
                       "dm6",
                       "sacCer3")
  current.genomes.file <- "https://igv.org/genomes/genomes.json"
  if (!url.exists(current.genomes.file))
    return(basic.offerings)
  current.genomes.raw <- readLines(current.genomes.file, warn = FALSE, skipNul = TRUE)
  tbl.genomes <- fromJSON(current.genomes.raw)
  tbl.genomes$id
})

#----------------------------------------------------------------------------------------------------
#' Obtain the chromosome and coordiates of the currently displayed genomic region.
#'
#'
#' @description Some caution is needed with this function when called right after a lengthy
#' browser operation - of which the main example is display a GenomicAlignmentTrack.  igv.js
#' does not at present allow us to delay the return from javascript pending completion of the
#' track rendering.  This does not pose much of a problem when you manipulate igv in the browser
#' from R in normal interactive mode:  simply wait for your last command to complete.  But
#' if you are running in programmatic mode, as we do when testing igvR, then caution is advised.
#' See the test_displayAlignment function in unitTests/test_igvR.R.
#'
#' @rdname getGenomicRegion
#' @aliases getGenomicRegion
#'
#' @param obj An object of class igvR
#'
#' @return A list with four fields: chrom (character), start(numeric), end(numeric), string(character)
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    getGenomicRegion(igv)
#'      # list(chrom="chr5", start=88717241, end=88884466, string="chr5:88,717,241-88,884,466")
#'    }
#'
setMethod("getGenomicRegion", "igvR", function(obj) {
  payload <- ""
  send(
    obj,
    list(
      cmd = "getGenomicRegion",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  x <- getBrowserResponse(obj)

  # x can be either the empty string or a "success" string on a prior call.
  # to be a legitimate chrom loc string, it must be >= 10 chararcters long
  # this is not a bulletproof check, but let it suffice for now (7 oct 2019)
  # the real solution lies in jim robinson adding the option to resolve a
  # track display promise only when the browser has finished rendering

  plausible.chromLoc.string <- nchar(x) >= 10 &&
    grepl(":", x, fixed = TRUE) && grepl("-", x, fixed = TRUE)

  if (!plausible.chromLoc.string)
    return("genomic region not available, please try again in a few moments")

  return(.parseChromLocString(x))
})

#----------------------------------------------------------------------------------------------------
#' Set the visible region, by explicit chromLoc string, or by named features in any curently loaded
#' annotation tracks
#'
#' @rdname showGenomicRegion
#' @aliases showGenomicRegion
#'
#' @param obj An object of class igvR
#' @param region A genomic location (rendered "chr5:9,234,343-9,236,000" or as a list:
#' list(chrom="chr9", start=9234343, end=9236000)) or a labeled annotation in a searchable track,
#' often a gene symbol, eg "MEF2C"
#'
#' @return  ""
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    x <- getGenomicRegion(igv)
#'       #--------------------
#'       # zoom out 2kb
#'       #--------------------
#'    showGenomicRegion(igv, with(x, sprintf("%s:%d-%d", chrom, start - 1000, end + 1000)))
#'    }
#'
setMethod("showGenomicRegion", "igvR", function(obj, region) {
  if (is.list(region)) {
    valid.list <- all(c("chrom", "start", "end") %in% names(region))
    stopifnot(valid.list)
    regionString <- sprintf("%s:%d-%d", region$chrom, region$start, region$end)
  } else if (is.character(region)) {
    regionString <- region
  } else {
    stop("must be a chromLoc string, e.g., 'chr1:10-60' or a search term, e.g., 'MYC'")
  }
  payload <- list(regionString = regionString)
  send(
    obj,
    list(
      cmd = "showGenomicRegion",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)

})

#----------------------------------------------------------------------------------------------------
#' zoom the genome view out by a factor of 2
#'
#' @rdname zoomOut
#' @aliases zoomOut
#'
#' @param obj An object of class igvR
#'
#' @return  ""
#'
#' @export
#'
setMethod("zoomOut", "igvR", function(obj) {
  send(
    obj,
    list(
      cmd = "zoomOut",
      callback = "handleResponse",
      status = "request",
      payload = ""
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)

})

#----------------------------------------------------------------------------------------------------
#' zoom the genome view in by a factor of 2
#'
#' @rdname zoomIn
#' @aliases zoomIn
#'
#' @param obj An object of class igvR
#'
#' @return  ""
#'
#' @export
#'
setMethod("zoomIn", "igvR", function(obj) {
  send(obj,
       list(
         cmd = "zoomIn",
         callback = "handleResponse",
         status = "request",
         payload = ""
       ))
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)

})

#----------------------------------------------------------------------------------------------------
#' Specify (supply) the javascript function run on track click event
#'
#' @rdname setTrackClickFunction
#' @aliases setTrackClickFunction
#'
#' @param obj An object of class igvR
#' @param javascriptFunction expressed as a 2-element named list: body + args
#'
#' @return  ""
#'
#' @export
#'
setMethod("setTrackClickFunction", "igvR", function(obj, javascriptFunction) {
  payload <- list(jsFunction = javascriptFunction)
  send(
    obj,
    list(
      cmd = "setTrackClickFunction",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  invisible(getBrowserResponse(obj))

})

#----------------------------------------------------------------------------------------------------
#' display the specified track in igv
#'
#' @rdname displayTrack
#' @aliases displayTrack
#'
#' @param obj An object of class igvR
#' @param track An object of some terminal (leaf) subclass of Track
#' @param deleteTracksOfSameName logical, default TRUE
#' @return  ""
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    base.loc <- 88883100
#'    tbl <- data.frame(chrom = rep("chr5", 3),
#'                      start = c(base.loc, base.loc + 100, base.loc + 250),
#'                      end = c(base.loc + 50, base.loc + 120, base.loc + 290),
#'                      name = c("a", "b", "c"),
#'                      score = runif(3),
#'                      strand = rep("*", 3),
#'                      stringsAsFactors = FALSE)
#'    track <- DataFrameAnnotationTrack("dataframeTest", tbl, color = "red",
#'                                       displayMode = "EXPANDED")
#'    showGenomicRegion(igv, "chr5:88,881,962-88,885,045")
#'    displayTrack(igv, track)
#'    }
setMethod("displayTrack", "igvR", function(obj, track, deleteTracksOfSameName = TRUE) {
  # branch and dispatch on the above 3 values

  track.info <- trackInfo(track)

  if (deleteTracksOfSameName) {
    removeTracksByName(obj, track@trackName)

  }

  track.info$trackType <- tolower(track.info$trackType)

  .log("--- igvR::displayTrack, track.info")
  .log(track.info)


  with(
    track.info,
    if (trackType == "variant" && source == "file" && fileFormat == "vcf")
      .displayVariantTrack(obj, track)
    else if (trackType == "annotation" && source == "file" && fileFormat == "bed")
      .displayAnnotationTrack(obj, track)
    else if (trackType == "quantitative" && source == "file" && fileFormat == "bedGraph")
      .displayQuantitativeTrack(obj, track)
    else if (trackType == "genomicalignment" && source == "file" && fileFormat == "bam")
      .displayAlignmentTrack(obj, track)
    else if (trackType == "remotealignment" && source == "url" && fileFormat == "bam")
      .displayRemoteAlignmentTrack(obj, track)
    else if (trackType == "pairedendannotation" && source == "file" && fileFormat == "bedpe")
      .displayBedpeInteractionsTrack(obj, track)
    else if (trackType == "gwas" && source == "file" && fileFormat == "gwas")
      .displayGWASTrack(obj, track)
    else if (trackType == "gwas" && source == "url" && fileFormat == "gwas")
      .displayGWASUrlTrack(obj, track)
    else if (trackType == "annotation" && fileFormat == "gff3")
      .displayGFF3Track(obj, track)
    else if (trackType == "alignment" && source == "url" && fileFormat == "cram")
      .displayCramTrack(obj, track)
    else
      stop(
        sprintf(
          "unrecogized track type, trackType: %s, source: %s, fileFormat: %s",
          trackType,
          source,
          fileFormat
        )
      )
  ) # with track.info

  while (!browserResponseReady(obj)) {
    service(100)
  }

  invisible(getBrowserResponse(obj))


}) # displayTrack
#----------------------------------------------------------------------------------------------------
.displayVariantTrack <- function(igv, track) {
  stopifnot("VariantTrack" %in% is(track))

  # we support direct and indirect variant tracks here:
  #    direct: a bioconductor VCF object is included in the track
  #  indirect: a URL and an indexURL to a vcf file on a http server is specified
  # in both cases the overall approach is the same: igv.js loads an http-served vcf
  # to make this work, a direct vcf is written to disk, below, and then served up
  # by the simple webserver built in to httpuv. since httpuv http requests do
  # not support range requests, the entire vcf file is by necessity loaded into
  # the browser.  we warn the user if they provide us with a big vcf object

  direct.unhosted.vcf <- !(is.list(track@vcf.url) &&
                             all(c("data", "index") %in% names(track@vcf.url)))

  if (direct.unhosted.vcf) {
    if (length(track@vcf.obj) > 10e5)
      .log(sprintf(
        "vcf objects above %d rows may take a long time to render in igvR",
        10e5
      ))
    temp.filename <- tempfile(fileext = ".vcf")
    .log(sprintf(
      "   writing vcf of size %d to %s",
      length(track@vcf.obj),
      temp.filename
    ))
    writeVcf(track@vcf.obj, temp.filename)
    dataURL <- sprintf("%s?%s", igv@uri, conv_fpath_to_uri_fpath(temp.filename))
    indexURL <- ""
  } else {
    dataURL <- track@vcf.url$data
    indexURL <- track@vcf.url$index
  }

  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    indexURL = indexURL,
    displayMode = track@displayMode,
    visibilityWindow = track@visibilityWindow,
    color = track@color,
    homvarColor = track@homvarColor,
    hetvarColor = track@hetvarColor,
    homrefColor = track@homrefColor,
    trackHeight = 200
  )

  send(
    igv,
    list(
      cmd = "displayVcfTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )

} # .displayVariantTrack
#----------------------------------------------------------------------------------------------------
.displayAlignmentTrack <- function(igv, track) {
  stopifnot("GenomicAlignmentTrack" %in% is(track))

  if (length(track@alignment) > 10e5)
    .log(sprintf(
      "alignment objects above %d rows may take a long time to render in igvR",
      10e5
    ))
  temp.filename <- tempfile(fileext = ".bam")
  .log(sprintf(
    "   writing bam file of size %d to %s",
    length(track@alignment),
    temp.filename
  ))
  export(track@alignment, temp.filename, format = "BAM")
  dataURL <- sprintf("%s?%s", igv@uri, conv_fpath_to_uri_fpath(temp.filename))
  .log(sprintf("bam url: %s", dataURL))
  indexURL <- sprintf("%s.bai", dataURL)
  .log(sprintf("bam track height: %d", track@height))

  # this will fail if color is neither a recognized name nor an #RRBBGG hex string

  hex.color <- rgb(t(col2rgb(track@color)) / 255)

  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    indexURL = indexURL,
    color = hex.color,
    visibilityWindow = track@visibilityWindow,
    trackHeight = track@height
  )

  send(
    igv,
    list(
      cmd = "displayAlignmentTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )

} # .displayAlignmentTrack
#----------------------------------------------------------------------------------------------------
.displayRemoteAlignmentTrack <- function(igv, track) {
  stopifnot("RemoteAlignmentTrack" %in% is(track))

  dataURL <- track@bamUrl
  .log(sprintf("bam url: %s", dataURL))
  indexURL <- track@bamIndex
  if (is.null(indexURL))
    indexURL <- sprintf("%s.bai", dataURL)
  .log(sprintf("bam track height: %d", track@height))

  # this will fail if color is neither a recognized name nor an #RRBBGG hex string

  hex.color <- rgb(t(col2rgb(track@color)) / 255)

  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    indexURL = indexURL,
    color = hex.color,
    visibilityWindow = track@visibilityWindow,
    trackHeight = track@height
  )

  send(
    igv,
    list(
      cmd = "displayAlignmentTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )

} # .displayRemoteAlignmentTrack

.displayCramTrack <- function(igv, track) {
  stopifnot("CramTrack" %in% is(track))

  dataURL <- track@cramUrl
  indexURL <- track@indexUrl

  # Color handling
  hex.color <- tryCatch(
    rgb(t(col2rgb(track@color)) / 255),
    error = function(e) "gray"
  )

  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    indexURL = indexURL,
    color = hex.color,
    visibilityWindow = track@visibilityWindow,
    trackHeight = track@height
  )

  # Send to a NEW javascript handler
  send(
    igv,
    list(
      cmd = "displayCramTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
}

#----------------------------------------------------------------------------------------------------
.writeMotifLogoImagesUpdateTrackNames <- function(tbl, igvApp.uri) {
  rows.with.motifdb <- grep("motifdb::", tbl$name, ignore.case = TRUE)

  if (length(rows.with.motifdb) == 0)
    return(tbl)

  for (i in rows.with.motifdb) {
    motif.id <- sub("motifdb::", "", tbl$name[i], ignore.case = TRUE)
    pwm <- MotifDb::MotifDb[[motif.id]]
    if (is.null(pwm))
      next

    filename <- tempfile(fileext = ".png")
    png(filename, width = 250, height = 250)
    seqLogo::seqLogo(pwm, xaxis = FALSE, yaxis = FALSE)
    dev.off()
    new.url <- sprintf("%s?%s", igvApp.uri, conv_fpath_to_uri_fpath(filename))
    tbl$name[i] <- sprintf(new.url)
  }

  tbl

} # .writeMotifLogoImagesUpdateTrackNames
#----------------------------------------------------------------------------------------------------
.displayAnnotationTrack <- function(igv, track) {
  stopifnot("igvAnnotationTrack" %in% is(track))
  track.info <- trackInfo(track)

  temp.filename <- tempfile(fileext = ".bed")

  if (track.info$class == "DataFrameAnnotationTrack") {
    tbl <- track@coreObject
    tbl <- tbl[order(tbl[, 1], tbl[, 2], decreasing = FALSE), ]
    motifDb.entries <- grep("MotifDb:", tbl$name, ignore.case = TRUE)
    if (length(motifDb.entries) > 0)
      tbl <- .writeMotifLogoImagesUpdateTrackNames(tbl, igv@uri)
    write.table(
      tbl,
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE,
      sep = "\t",
      file = temp.filename
    )
  } else if (track.info$class == "UCSCBedAnnotationTrack") {
    gr.bed <- track@coreObject
    export(gr.bed, temp.filename, format = "BED")
  } else if (track.info$class == "GRangesAnnotationTrack") {
    gr.bed <- track@coreObject
    export(gr.bed, temp.filename, format = "BED")
  } else {
    stop("cannot display annotation track of class %s",
         track.info$class)
  }

  .log(sprintf(
    "-------- displayAnnotationTrack, trackName: %s",
    track@trackName
  ))
  .log(sprintf(
    "igvR:::.displayAnnotationTrack, temp.filename: %s",
    temp.filename
  ))
  .log(sprintf("       file.exists? %s", file.exists(temp.filename)))

  dataURL <- sprintf("%s?%s", igv@uri, conv_fpath_to_uri_fpath(temp.filename))
  indexURL <- ""


  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    indexURL = indexURL,
    displayMode = track@displayMode,
    color = track@color,
    trackHeight = track@height
  )

  send(
    igv,
    list(
      cmd = "displayBedTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )


} # .displayAnnotationTrack
#----------------------------------------------------------------------------------------------------
.displayQuantitativeTrack <- function(igv, track) {
  stopifnot("QuantitativeTrack" %in% is(track))
  track.info <- trackInfo(track)
  stopifnot(
    track.info$class %in% c(
      "DataFrameQuantitativeTrack",
      "UCSCBedGraphQuantitativeTrack",
      "GRangesQuantitativeTrack"
    )
  )

  temp.filename <- tempfile(fileext = ".bedgraph")

  if (track.info$class == "DataFrameQuantitativeTrack") {
    tbl <- track@coreObject
    tbl <- tbl[order(tbl[, 1], tbl[, 2], decreasing = FALSE), ]
    .log(sprintf("writing data.frame quantitative track to %s", temp.filename))
    write.table(
      tbl,
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE,
      sep = "\t",
      file = temp.filename
    )
  } else if (track.info$class == "UCSCBedGraphQuantitativeTrack") {
    gr.bedGraph <- track@coreObject
    export(gr.bedGraph, temp.filename, format = "bedGraph")
  } else if (track.info$class == "GRangesQuantitativeTrack") {
    gr <- track@coreObject
    # identify score column.  we want just chrom, start, end, score
    if (!NCOL(mcols(gr)) == 1)
      stop("must have exactly one numeric metadata column")
    tbl.tmp <- as.data.frame(gr) #nolint
    scores <- tbl.tmp[, NCOL(tbl.tmp)]
    if (!("numeric" %in% is(scores)))
      stop("single metadata column, interpreted as scores, must be numeric")
    tbl.tmp <- tbl.tmp[, c(seq_len(3), NCOL(tbl.tmp))]
    tbl.tmp.ordered <- tbl.tmp[order(tbl.tmp[, 1], tbl.tmp[, 2], decreasing = FALSE), ]
    .log(sprintf("writing GRangesQuantitativeTrack to %s", temp.filename))
    write.table(
      tbl.tmp.ordered,
      sep = "\t",
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE,
      file = temp.filename
    )
  }

  dataURL <- sprintf("%s?%s", igv@uri, conv_fpath_to_uri_fpath(temp.filename))
  indexURL <- ""
  .log(sprintf("asking brower to display: %s", dataURL))

  payload <- list(
    name = track@trackName,
    fileFormat = track.info$fileFormat,
    dataURL = dataURL,
    indexURL = indexURL,
    color = track@color,
    trackHeight = track@height,
    autoscale = track@autoscale,
    min = track@min,
    max = track@max
  )

  .log(sprintf("--- to igvApp.js: displayQuantitativeTrackFromUrl"))
  print(payload)
  send(
    igv,
    list(
      cmd = "displayQuantitativeTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )


} # .displayQuantitativeTrack
#----------------------------------------------------------------------------------------------------
.displayBedpeInteractionsTrack <- function(igv, track) {
  stopifnot("BedpeInteractionsTrack" %in% is(track))
  track.info <- trackInfo(track)

  temp.filename <- tempfile(fileext = ".bedpe")

  tbl <- track@coreObject
  tbl <- tbl[order(tbl[, 1], tbl[, 2], decreasing = FALSE), ]
  write.table(
    tbl,
    row.names = FALSE,
    col.names = FALSE,
    quote = FALSE,
    sep = "\t",
    file = temp.filename
  )

  .log(
    sprintf(
      "-------- .displayBedpeInteractionsTrack, trackName: %s",
      track@trackName
    )
  )
  .log(sprintf("         temp.filename: %s", temp.filename))
  .log(sprintf("       file.exists? %s", file.exists(temp.filename)))

  dataURL <- sprintf("%s?%s", igv@uri, conv_fpath_to_uri_fpath(temp.filename))
  indexURL <- ""

  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    indexURL = indexURL,
    displayMode = track@displayMode,
    color = track@color,
    trackHeight = track@height
  )

  send(
    igv,
    list(
      cmd = "displayBedpeInteractionsTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )

} # .displayBedpeInteractionsTrack
#----------------------------------------------------------------------------------------------------
.displayGWASTrack <- function(igv, track) {
  .log(sprintf("--- entering .displayGWASTrack"))
  stopifnot("GWASTrack" %in% is(track))
  track.info <- trackInfo(track)

  temp.filename <- tempfile(fileext = ".GWAS")
  tbl <- track@coreObject

  gwas.format <- "gwas"

  write.table(
    tbl,
    row.names = FALSE,
    col.names = TRUE,
    quote = FALSE,
    sep = "\t",
    file = temp.filename
  )

  .log(sprintf("-------- .displayGWASTrack, trackName: %s", track@trackName))
  .log(sprintf("         temp.filename: %s", temp.filename))
  .log(sprintf("       file.exists? %s", file.exists(temp.filename)))

  dataURL <- sprintf("%s?%s", igv@uri, conv_fpath_to_uri_fpath(temp.filename))
  indexURL <- ""

  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    dataFormat = "gwas",
    type = "gwas",
    indexURL = indexURL,
    color = track@color,
    trackHeight = track@height,
    chromCol = track@chrom.col,
    posCol = track@pos.col,
    pvalCol = track@pval.col,
    autoscale = track@autoscale,
    min = track@min,
    max = track@max,
    colorTable = track@colorTable
  )

  .log("--- about to request 'displayGWASTrackFromUrl'")

  send(
    igv,
    list(
      cmd = "displayGWASTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )

} # .displayGWASTrack
#----------------------------------------------------------------------------------------------------
.displayGWASUrlTrack <- function(igv, track) {
  .log(sprintf("--- entering .displayGWASTrack"))
  stopifnot("GWASUrlTrack" %in% is(track))
  track.info <- trackInfo(track)

  gwas.format <- "gwas"

  .log(sprintf(
    "-------- .displayGWASUrlTrack, trackName: %s",
    track@trackName
  ))

  dataURL <- track@coreObject

  payload <- list(
    name = track@trackName,
    dataURL = dataURL,
    dataFormat = "gwas",
    type = "gwas",
    indexURL = "",
    displayMode = "EXPANDED",
    trackHeight = track@height,
    chromCol = track@chrom.col,
    posCol = track@pos.col,
    pvalCol = track@pval.col,
    autoscale = track@autoscale,
    min = track@min,
    max = track@max,
    color = track@color,
    colorTable = track@colorTable
  )

  .log("--- about to request 'displayGWASTrakFromUrl'")
  .log(payload)

  send(
    igv,
    list(
      cmd = "displayGWASTrackFromUrl",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )

} # .displayGWASUrlTrack
#----------------------------------------------------------------------------------------------------
.displayGFF3Track <- function(igv, track) {
  .log(sprintf("--- entering .displayGFF3Track"))
  stopifnot("GFF3Track" %in% is(track))
  track.info <- trackInfo(track)

  payload <- list(
    name = track@trackName,
    displayMode = track@displayMode,
    color = track@color,
    trackHeight = track@height,
    colorTable = track@colorTable,
    colorBy = track@colorByAttribute
  )

  if (!is.na(track@url) && grepl("^http", track@url)) {
    payload$dataURL <- track@url
    payload$indexURL <- track@indexURL
  }

  if (is.na(track@url) && NROW(track@tbl) > 0) {
    temp.filename <- tempfile(fileext = ".GFF3")
    write.table(
      track@tbl,
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE,
      sep = "\t",
      file = temp.filename
    )
    payload$dataURL <- sprintf("%s?%s", igv@uri, conv_fpath_to_uri_fpath(temp.filename))
    payload$indexURL <- ""
  }

  .log("-------- .displayGFF3Track, trackName: %s", track@trackName)
  .log("         temp.filename: %s", temp.filename)
  .log(sprintf("       file.exists? %s", file.exists(temp.filename)))
  .log("--- about to request 'displayGFF3TrakFromUrl'")
  .log(payload)

  send(
    igv,
    list(
      cmd = "displayGFF3Track",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )

} # .displayGFF3Track
#----------------------------------------------------------------------------------------------------
#' Hide or show igv track labels
#'
#' @rdname showTrackLabels
#' @aliases showTrackLabels
#'
#' @param obj An object of class igvR
#' @param newState logigal, either TRUE or FALSE
#'
#' @return  ""
#'
#' @export
#'
setMethod("showTrackLabels", "igvR", function(obj, newState) {
  payload <- list(newState = newState)
  send(
    obj,
    list(
      cmd = "showTrackLabels",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  invisible(getBrowserResponse(obj))

})

#----------------------------------------------------------------------------------------------------
#' Get the names of all the tracks currently displayed in igv
#'
#' @rdname getTrackNames
#' @aliases getTrackNames
#'
#' @param obj An object of class igvR
#'
#' @return A character vector
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg19")
#'    getTrackNames(igv) # "Gencode v18"
#'    }
setMethod("getTrackNames", "igvR", function(obj) {
  payload <- ""
  send(
    obj,
    list(
      cmd = "getTrackNames",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)

})

#----------------------------------------------------------------------------------------------------
#' Remove named tracks
#'
#' @rdname removeTracksByName
#' @aliases removeTracksByName
#'
#' @param obj An object of class igvR
#' @param trackNames a character vector
#'
#' @return A character vector
#'
#' @seealso getTrackNames
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg19")
#'    showGenomicRegion(igv, "MEF2C")
#'      # create three arbitrary tracks
#'    base.loc <- 88883100
#'    tbl <- data.frame(chrom = rep("chr5", 3),
#'                      start = c(base.loc, base.loc + 100, base.loc + 250),
#'                      end = c(base.loc + 50, base.loc + 120, base.loc + 290),
#'                      name = c("a", "b", "c"),
#'                      score = runif(3),
#'                      strand = rep("*", 3),
#'                      stringsAsFactors = FALSE)
#'    track.1 <- DataFrameAnnotationTrack("track.1", tbl, color = "red", displayMode = "SQUISHED")
#'    track.2 <- DataFrameAnnotationTrack("track.2", tbl, color = "blue", displayMode = "SQUISHED")
#'    track.3 <- DataFrameAnnotationTrack("track.3", tbl, color = "green", displayMode = "SQUISHED")
#'    displayTrack(igv, track.1)
#'    displayTrack(igv, track.2)
#'    displayTrack(igv, track.3)
#'    removeTracksByName(igv, "track.2")
#'      #----------------------------------------
#'      # bulk removal of the remaining tracks,
#'      # but leave the h19 reference track
#'      #----------------------------------------
#'    removeTracksByName(igv, getTrackNames(igv)[-1])
#'    }
setMethod("removeTracksByName", "igvR", function(obj, trackNames) {
  payload <- trackNames
  send(
    obj,
    list(
      cmd = "removeTracksByName",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)

})

#' Remove named tracks
#'
#' @rdname setTrackHeight
#' @aliases setTrackHeight
#'
#' @param obj An object of class igvR
#' @param trackName a character string
#' @param newHeight integer, in ixels
#'
#' @return nothing
#'
#' @seealso getTrackNames
#'
#' @export
#'
setMethod("setTrackHeight", "igvR", function(obj, trackName, newHeight) {
  .log(sprintf(
    "--- entering igvR::setTrackHeight: %s, %d",
    trackName,
    newHeight
  ))
  payload <- list(trackName = trackName, newHeight = newHeight)

  send(
    obj,
    list(
      cmd = "setBrowserTrackHeight",
      callback = "handleResponse",
      status = "request",
      payload = payload
    )
  )
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)

})

#----------------------------------------------------------------------------------------------------
#' Get entire igv browser image in svg
#'
#' @rdname saveToSVG
#' @aliases saveToSVG
#'
#' @param obj An object of class igvR
#' @param filename character string, the name of the file to which the svg text will be written
#'
#' @return A character vector
#'
#' @export
#'

setMethod("saveToSVG", "igvR", function(obj, filename) {
  send(obj,
       list(
         cmd = "getSVG",
         callback = "handleResponse",
         status = "request",
         payload = ""
       ))
  while (!browserResponseReady(obj)) {
    service(100)
  }
  svgText <- getBrowserResponse(obj)

  file <- file(filename)
  write(svgText, file)
  close(file)
  return(sprintf("%d characters written to %s", nchar(svgText), filename))
})

#----------------------------------------------------------------------------------------------------
#' turn mottif log popups on or off
#'
#' @description
#' Some tracks represent transcription factor binding sites, traditionally represented
#' as a motif logo.  use this method to enable that capability - which depends upon
#' a properly constructed tbl.regions data.frame in a DataFrameAnnotationTrack:
#' in addition to the usual (and mandatory) chrom, start, and end columns.  To enable
#' track-click popups over  binding site, tbl.regions data.frame must also have a "name"
#' column, which this format, by example:
#'    "MotifDb::Hsapiens-HOCOMOCOv10-MEF2C_HUMAN.H10MO.C"
#' The first part of the name, "MotifDb::", tells igv you want to view the specified MotifDb
#' pwm (motif logo, a matrix) when the binding site track element is clicked.
#'
#' Limitations:  This method only works after a call to setGenome(igv, "your genome of interest").
#'               It only works with DataFrameAnnotationTrack objects (for now)
#'
#' @rdname enableMotifLogoPopups
#' @aliases enableMotifLogoPopups
#'
#' @param obj An object of class igvR
#' @param status TRUE or FALSE
#'
#' @return No return value, called for side effects
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    new.region <- "chr5:88,882,214-88,884,364"
#'    showGenomicRegion(igv, new.region)
#'    base.loc <- 88883100
#'    element.names <- c("MotifDb::Hsapiens-HOCOMOCOv10-MEF2C_HUMAN.H10MO.C",
#'                       "fubar",
#'                       "MotifDb::Hsapiens-jaspar2018-MEF2C-MA0497.1")
#'
#'    tbl.regions <- data.frame(chrom = rep("chr5", 3),
#'                              start = c(base.loc, base.loc + 100, base.loc + 250),
#'                              end = c(base.loc + 50, base.loc + 120, base.loc + 290),
#'                              name = element.names,
#'                              score = round(runif(3), 2),
#'                              strand = rep("*", 3),
#'                              stringsAsFactors = FALSE)
#'
#'    track <- DataFrameAnnotationTrack("dataframeTest", tbl.regions, color = "darkGreen", displayMode = "EXPANDED")
#'    displayTrack(igv, track)
#'    }
#'
#' @export
#'
setMethod("enableMotifLogoPopups", "igvR", function(obj, status) {
  body.parts <- c(
    "var returnValue = undefined;",
    "popoverData.forEach(function(i){",
    "   if(i.name==\"name\" && i.value.startsWith(\"http:\")){",
    "      var url = i.value;",
    "      console.log(url);",
    "      var tag = \"<img src='\" + url + \"' width=300'/>\";",
    "      console.log(tag);",
    "      returnValue=tag;",
    "      };",
    "   });",
    "   console.log(\"--- returnValue:\");",
    "   console.log(returnValue);",
    "   return(returnValue);"
  )
  body <- paste(body.parts, collapse = " ")
  x <- list(arguments = "track, popoverData", body = body)
  setTrackClickFunction(obj, x)
})

#----------------------------------------------------------------------------------------------------
myQP <- function(queryString) {
  # for reasons not quite clear, the query string comes in with extra characters
  # following the expected filename:
  #
  #  "?sampleStyle.js&_=1443650062946" #nolint
  #
  # check for that, cleanup the string, then see if the file can be found

  ampersand.loc <- as.integer(regexpr("&", queryString, fixed = TRUE))

  if (ampersand.loc > 0) {
    queryString <- substring(queryString, 1, ampersand.loc - 1)

  }

  questionMark.loc <- as.integer(regexpr("?", queryString, fixed = TRUE))

  if (questionMark.loc == 1)
    queryString <- substring(queryString, 2, nchar(queryString))

  filename <- queryString


  if (!file.exists(filename))
    return(list(
      contentType = "text/html",
      body = sprintf("file not found: %s", filename)
    ))

  file.extension <- strsplit(basename(filename), ".", fixed = TRUE)[[1]][2]

  if (file.extension == "png") {
    rawVector <- readBin(filename, raw(), n = file.size(filename))
    return(list(contentType = "image/png", body = rawVector))
  }

  if (file.extension == "bam") {
    rawVector <- readBin(filename, raw(), n = file.size(filename))
    return(list(contentType = "application/octet-stream", body = rawVector))
  }

  # reconstitute linefeeds though collapsing file into one string, so json
  # structure is intact, and any "//" comment tokens only affect one line

  text <- paste(scan(
    filename,
    what = character(0),
    sep = "\n",
    quiet = TRUE
  ),
  collapse = "\n")

  return(list(contentType = "text/html", body = text))


} # myQP
#----------------------------------------------------------------------------------------------------
# convert a local file path into a path suitable for the query-string portion of a
# data URL.  igv.js getFilename() extracts the file name by looking for the last "/",
# so on Windows (where tempfile() returns backslash-separated paths) the raw path
# yields no usable file name, no file format, and the browser error
# "Could not determine track type for file: ..." (issue #30).
#' convert file path to URI-compatible file path
#'
#' On operating systems with a file separator other than "/" (i.e., Windows),
#' convert the file separator to "/" so that igv.js can extract the file name
#' (and infer the file format) from a data URL of the form "http://host:port?path".
#'
#' @param fpath character string, a local file path
#'
#' @return character string, a URI-compatible file path
#'
#' @keywords internal
conv_fpath_to_uri_fpath <- function(fpath) {
  gsub("\\", "/", fpath, fixed = TRUE)
} # conv_fpath_to_uri_fpath
#----------------------------------------------------------------------------------------------------
.parseChromLocString <- function(chromLocString) {
  chromLocString.orig <- chromLocString
  chromLocString <- gsub(",", "", chromLocString)

  tokens.0 <- strsplit(chromLocString, ":", fixed = TRUE)[[1]]
  stopifnot(length(tokens.0) == 2)
  chrom <- tokens.0[1]
  if (!grepl("chr", chrom))
    chrom <- sprintf("chr%s", chrom)

  tokens.1 <- strsplit(tokens.0[2], "-")[[1]]
  stopifnot(length(tokens.1) == 2)
  start <- as.integer(tokens.1[1])
  end <- as.integer(tokens.1[2])
  width <- 1 + end - start

  return(list(
    chrom = chrom,
    start = start,
    end = end,
    width = width,
    string = chromLocString.orig
  ))

} # .parseChromLocString
#-----------------------------------------------------------------------------------------------------------------------
