#' @importFrom methods new is callNextMethod
#' @import BiocGenerics
#' @import httpuv
#' @import BrowserViz
#' @import GenomicRanges
#' @import GenomicAlignments
#' @import VariantAnnotation
#' @importFrom rtracklayer export import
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
# The genome is igv.js's default ("hg38"); setGenome/setCustomGenome
# re-render it (stage 3). Local genome files, when given, are handed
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
  env$title <- title
  # an .igvR object without a BrowserViz connection: only the new slot
  # carries state; the inherited BrowserViz methods are never dispatched
  # (send / browserResponseReady / service / ... below branch on it).
  .igvR(uri = tr$url, port = tr$port, quiet = quiet, widgetTransport = env)
} # .igvRWidget

#----------------------------------------------------------------------------------------------------
# widget-path replies: the shim answers a request by posting an input
# named browserResponse.<id>. .waitForInput pumps httpuv (with a timeout,
# R1) until it arrives and returns it. It is NOT stored as the current
# browser response: env$response belongs to the polled send() /
# browserResponseReady() path.
.widgetRequest <- function(obj, cmd, payload) {
  tr <- .widgetTransportOpen(obj)
  if (is.null(tr))
    stop("the widget transport is closed")
  env <- obj@widgetTransport
  env$counter <- env$counter + 1L
  id <- as.character(env$counter)
  # waits on its OWN id and leaves env$pendingId / env$response alone:
  # a send() pending (or harvested) while this request pumps httpuv keeps
  # its reply for the browserResponseReady() polling loop
  tr$session$sendCustomMessage("igvR",
                               list(cmd = cmd, id = id, payload = payload))
  name <- paste0("browserResponse.", id)
  value <- .waitForInput(tr, name)
  rm(list = name, envir = tr$inputs)
  # the reply is returned, never stored: env$response belongs to the
  # polled send() path, and a reply harvested there while this request
  # waited must not be overwritten
  value
} # .widgetRequest

#----------------------------------------------------------------------------------------------------
# M2 stage 3: the widget transport handle, erroring when it is missing or
# closed (there is no BrowserViz connection to fall back to).
.widgetTransportRequired <- function(obj) {
  tr <- .widgetTransportOpen(obj)
  if (is.null(tr))
    stop("the widget transport is closed")
  tr
} # .widgetTransportRequired

# M2 stage 3: re-render the widget with a new genome spec on the widget
# path. Design: start a NEW transport for the spec (igvShiny has no
# "change genome" message; its own apps re-render the widget with new
# genomeOptions), open it in the viewer, wait for the new page to report
# igvReady (bounded by getOption("igvR.timeout", 30)), then close the old
# transport. The igvR object is kept: its widgetTransport slot (an
# environment, shared by all copies of the object) points at the new
# transport as soon as it exists, so the page can connect while the wait
# runs. On any failure the old transport is restored, live and untouched.
# Custom localFiles genome files are copied into the NEW transport's own
# tracks directory by .startTransport (stage 2 machinery).
# Returns the new transport. The live state travels in the shared
# widgetTransport environment slot: S4 objects are copied on modification,
# so slot assignment here could not update the caller's object (the same
# is true of the BrowserViz path's inherited state).
.widgetSetGenome <- function(obj, genomeOptions) {
  old <- .widgetTransportRequired(obj)
  env <- obj@widgetTransport
  saved <- list(response = env$response, pendingId = env$pendingId)
  title <- if (is.null(env$title)) "igvR" else env$title
  tr <- .startTransport(genomeOptions, id = "igvR", title = title, open = TRUE)
  # on.exit, not tryCatch: an interrupt (Esc, Ctrl-C) during the wait must
  # roll back too; the old transport gets its pending reply state back
  done <- FALSE
  on.exit(if (!done) {
    tr$close()
    env$transport <- old
    env$response <- saved$response
    env$pendingId <- saved$pendingId
  })
  env$transport <- tr
  env$response <- NULL
  env$pendingId <- NULL
  .waitForInput(tr, "igvReady")
  done <- TRUE
  old$close()
  tr
} # .widgetSetGenome

# M2 stage 3: custom-genome arguments -> igvShiny genome spec. Remote
# URLs ("http"/"https") stay remote; local files are served by the
# transport from the object's own tracks directory. Arguments igvShiny's
# spec has no place for are reported, not silently dropped.
.widgetCustomGenomeSpec <- function(genomeName, fastaURL, fastaIndexURL,
                                    chromosomeAliasURL, cytobandURL,
                                    geneAnnotationName, geneAnnotationURL,
                                    geneAnnotationTrackHeight,
                                    geneAnnotationTrackColor,
                                    initialLocus, visibilityWindow) {
  unsupported <- c(chromosomeAliasURL = !is.na(chromosomeAliasURL),
                   cytobandURL = !is.na(cytobandURL),
                   geneAnnotationName = !is.na(geneAnnotationName),
                   geneAnnotationTrackHeight = !isTRUE(geneAnnotationTrackHeight == 200),
                   geneAnnotationTrackColor = !identical(geneAnnotationTrackColor, "darkblue"),
                   visibilityWindow = !isTRUE(visibilityWindow == 1000000))
  if (any(unsupported))
    stop(sprintf("not supported on the widget transport: %s",
                 toString(names(unsupported)[unsupported])))
  remote <- grepl("^https?://", fastaURL)
  if (remote != grepl("^https?://", fastaIndexURL))
    stop("fastaURL and fastaIndexURL must both be URLs or both be local files")
  annotation <- geneAnnotationURL
  if (!is.na(annotation) && remote != grepl("^https?://", annotation))
    stop("geneAnnotationURL must be a URL when the fasta is a URL, or a local file otherwise")
  # igvShiny's spec carries one genome name; use the descriptive
  # genomeName (the id stays available as the method's short name)
  igvShiny::parseAndValidateGenomeSpec(
      genomeName = genomeName,
      initialLocus = initialLocus,
      stockGenome = FALSE,
      dataMode = if (remote) "http" else "localFiles",
      fasta = fastaURL,
      fastaIndex = fastaIndexURL,
      genomeAnnotation = annotation)
} # .widgetCustomGenomeSpec

# M2 stage 5: a request igvShiny answers on its own input (igvShiny >= 1.11.5,
# which Imports requires): the message carries a requestId and the reply,
# list(requestId, ...) on <replyPrefix>.<id>, is kept by the transport under
# "<replyPrefix>.<id>#<requestId>" only while this request is registered as
# expected (see .transportInputName): a late reply to an earlier (timed-out)
# request, a reply nobody asked for, a locuschange event or a reply to a
# nested request cannot pass for this one, nor remove it. The wait is
# bounded by getOption("igvR.timeout", 30); on the way out (reply, timeout
# or interrupt) only this request's registration and reply are removed.
.igvShinyRequest <- function(obj, type, replyPrefix, fields = list()) {
  tr <- .widgetTransportRequired(obj)
  env <- obj@widgetTransport
  requestId <- (if (is.null(env$requestId)) 0L else env$requestId) + 1L
  env$requestId <- requestId
  key <- sprintf("%s.%s#%d", replyPrefix, tr$id, requestId)
  assign(key, TRUE, envir = tr$expected)
  on.exit(for (e in list(tr$expected, tr$inputs))
    if (exists(key, envir = e, inherits = FALSE)) rm(list = key, envir = e),
    add = TRUE)
  tr$session$sendCustomMessage(
      type, c(list(elementID = tr$id, requestId = requestId), fields))
  .waitForInput(tr, key)
} # .igvShinyRequest

# M2 stage 3: the displayed region on the widget path, as a chromLoc string
# ("" for a reply without one); igvShiny answers after the searches already
# issued.
.widgetGenomicRegion <- function(obj) {
  region <- .igvShinyRequest(obj, "getGenomicRegion",
                           "currentGenomicRegionReply")$region
  if (is.character(region) && length(region) == 1L && !is.na(region)) region else ""
} # .widgetGenomicRegion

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
# getGenomicRegion, showGenomicRegion, removeTracksByName, zoomIn, zoomOut,
# getTrackNames, setTrackHeight, showTrackLabels and saveToSVG: the S4
# generics come from igvShiny (dispatch on `session`); igvR only adds
# methods for its class, so attaching igvShiny no longer masks them.
setGeneric("setTrackClickFunction", signature = "obj", function(obj, javascriptFunction)
  standardGeneric("setTrackClickFunction"))
setGeneric("displayTrack", signature = "obj", function(obj, track, deleteTracksOfSameName = TRUE)
  standardGeneric("displayTrack"))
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
# httpuv). Stage 3 delegates navigation (showGenomicRegion,
# getGenomicRegion, removeTracksByName, setGenome, setCustomGenome,
# getSupportedGenomes) to igvShiny's handlers; track methods still use
# the BrowserViz message protocol until stages 4-6 delegate them.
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
    # closed while a reply was outstanding: the reply can never arrive,
    # so the polling loop must stop instead of spinning forever
    if (is.null(tr))
      stop("the widget transport is closed")
    name <- paste0("browserResponse.", env$pendingId)
    if (exists(name, envir = tr$inputs, inherits = FALSE)) {
      env$response <- get(name, envir = tr$inputs)
      rm(list = name, envir = tr$inputs)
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
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' the widget is re-rendered with the spec from
#' \code{igvShiny::parseAndValidateGenomeSpec()} (new transport opened in the
#' viewer, old one closed once the new page reports igvReady; the igvR object
#' is kept). The wait is bounded by \code{getOption("igvR.timeout", 30)}.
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

  # M2 stage 3: on the widget path, re-render the igvShiny widget with the
  # new genome spec; the default BrowserViz path below is unchanged.
  if (!is.null(.widgetTransport(obj))) {
    if (identical(genomeName, "custom"))
      stop("use setCustomGenome() for a custom genome")
    spec <- igvShiny::parseAndValidateGenomeSpec(genomeName, initialLocus = "all")
    invisible(.widgetSetGenome(obj, spec))
    return(invisible(""))
  }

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
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' the genome is specified through \code{igvShiny::parseAndValidateGenomeSpec()}:
#' remote URLs stay remote, local files are served from the object's own tracks
#' directory. The widget is re-rendered (new transport opened in the viewer, old
#' one closed once the new page reports igvReady; the igvR object is kept), with
#' the wait bounded by \code{getOption("igvR.timeout", 30)}. Arguments igvShiny's
#' spec has no place for (chromosomeAliasURL, cytobandURL, geneAnnotationName,
#' non-default geneAnnotationTrackHeight/Color, non-default visibilityWindow)
#' raise an error instead of being silently ignored. igvShiny also keeps a copy
#' of local genome files in its shared tracks directory; a failed re-render
#' does not remove it.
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

  # M2 stage 3: on the widget path, re-render the igvShiny widget with the
  # custom genome spec; the default BrowserViz path below is unchanged.
  if (!is.null(.widgetTransport(obj))) {
    spec <- .widgetCustomGenomeSpec(genomeName, fastaURL, fastaIndexURL,
                                    chromosomeAliasURL, cytobandURL,
                                    geneAnnotationName, geneAnnotationURL,
                                    geneAnnotationTrackHeight,
                                    geneAnnotationTrackColor,
                                    initialLocus, visibilityWindow)
    invisible(.widgetSetGenome(obj, spec))
    return(invisible(""))
  }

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
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' this answers from the built-in offerings without a browser round-trip or
#' network access (the same list as \code{currently.supported.stock.genomes(test = TRUE)}
#' and \code{igvShiny::get_basic_genomes()}). Stock genomes still need network
#' access in the browser itself when loaded.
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
  # M2 stage 3: the widget path answers offline from the built-in list;
  # the default BrowserViz path below is unchanged.
  if (!is.null(.widgetTransport(obj)))
    return(igvShiny::get_basic_genomes())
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
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id not used by igvR (an igvR object is bound to one viewer); leave it out
#'
#' @return A list with five fields: chrom (character), start (integer), end (integer),
#' width (numeric) and string (character); if the browser has no region yet, the
#' character string "genomic region not available, please try again in a few moments"
#'
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' the request goes to igvShiny's getGenomicRegion handler; the wait is bounded
#' by \code{getOption("igvR.timeout", 30)}. The request carries an id and the
#' reply (input \code{currentGenomicRegionReply.igvR}) reports the region after
#' the searches already issued; locuschange events and replies to other
#' requests are ignored. The reply is parsed exactly
#' like the default path's, so the returned shape is unchanged.
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    getGenomicRegion(igv)
#'      # list(chrom="chr5", start=88717241, end=88884466, width=167226,
#'      #      string="chr5:88,717,241-88,884,466")
#'    }
#'
setMethod("getGenomicRegion", "igvR", function(session, id) {
  if (!missing(id))
    stop("an igvR object is bound to one viewer: call getGenomicRegion(igv) without id",
         call. = FALSE)
  obj <- session
  # M2 stage 3: on the widget path, request the region from igvShiny's
  # getGenomicRegion handler (see .igvShinyRequest).
  if (!is.null(.widgetTransport(obj)))
    return(.genomicRegionFromChromLocString(.widgetGenomicRegion(obj)))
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
  .genomicRegionFromChromLocString(x)
})

# shared reply parsing for both transports: the browser's chromLoc string
# becomes the list(chrom, start, end, width, string) igvR has always
# returned; a reply that is not a plausible chromLoc string (e.g. an empty
# or "success" string from a prior call) yields the retry hint instead.
.genomicRegionFromChromLocString <- function(x) {
  # x can be either the empty string or a "success" string on a prior call.
  # to be a legitimate chrom loc string, it must be >= 10 chararcters long
  # this is not a bulletproof check, but let it suffice for now (7 oct 2019)
  # the real solution lies in jim robinson adding the option to resolve a
  # track display promise only when the browser has finished rendering

  plausible.chromLoc.string <- nchar(x) >= 10 &&
    grepl(":", x, fixed = TRUE) && grepl("-", x, fixed = TRUE)

  if (!plausible.chromLoc.string)
    return("genomic region not available, please try again in a few moments")

  .parseChromLocString(x)
} # .genomicRegionFromChromLocString

# igvShiny's generics are (session, id, value); igvR calls them as
# (igv, value) or (igv, value = ...). Exactly one of the two must be given.
.positionalArg <- function(id, value, name) {
  if (missing(id) == missing(value))
    stop(sprintf("give %s once: positionally or as %s = ", name, name),
         call. = FALSE)
  if (missing(value)) id else value
}

#----------------------------------------------------------------------------------------------------
#' Set the visible region, by explicit chromLoc string, or by named features in any curently loaded
#' annotation tracks
#'
#' @rdname showGenomicRegion
#' @aliases showGenomicRegion
#'
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id the region when given positionally, \code{showGenomicRegion(igv, "MEF2C")};
#' leave it out when passing \code{region = }
#' @param region A genomic location (rendered "chr5:9,234,343-9,236,000" or as a list:
#' list(chrom="chr9", start=9234343, end=9236000)) or a labeled annotation in a searchable track,
#' often a gene symbol, eg "MEF2C"
#'
#' @return  ""
#'
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' the region is sent to igvShiny's showGenomicRegion handler (message
#' \code{list(region = regionString, elementID = "igvR")}), which calls
#' \code{igvBrowser.search()}. Like igvShiny's own sender, this does not wait
#' for the search to land; a following \code{getGenomicRegion()} reads the
#' region the page has reached.
#'
#' \code{showGenomicRegion}, \code{getGenomicRegion} and
#' \code{removeTracksByName} are igvShiny's S4 generics, re-exported by igvR
#' with a method for the igvR class, so the order in which igvR and igvShiny
#' are attached does not matter.
#'
#' @importFrom igvShiny showGenomicRegion getGenomicRegion removeTracksByName
#' @export showGenomicRegion getGenomicRegion removeTracksByName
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
setMethod("showGenomicRegion", "igvR", function(session, id, region) {
  obj <- session
  region <- .positionalArg(id, region, "region")
  if (is.list(region)) {
    valid.list <- all(c("chrom", "start", "end") %in% names(region))
    stopifnot(valid.list)
    regionString <- sprintf("%s:%d-%d", region$chrom, region$start, region$end)
  } else if (is.character(region)) {
    # unclass: a "json"-classed string would go out verbatim, unquoted
    regionString <- as.vector(unclass(region))
  } else {
    stop("must be a chromLoc string, e.g., 'chr1:10-60' or a search term, e.g., 'MYC'")
  }
  # M2 stage 3: on the widget path, send the SAME message igvShiny's
  # showGenomicRegion ANY method sends (m2-ref/igvShiny/R/igvShiny.R:498):
  # type "showGenomicRegion", list(region = ..., elementID = id).
  if (!is.null(.widgetTransport(obj))) {
    tr <- .widgetTransportRequired(obj)
    tr$session$sendCustomMessage("showGenomicRegion",
                                 list(region = regionString, elementID = tr$id))
    return(invisible(""))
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
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id not used by igvR (an igvR object is bound to one viewer); leave it out
#'
#' @return  \code{""}; on the widget transport invisibly, once the request is sent
#'
#' @details \code{zoomIn}, \code{zoomOut}, \code{getTrackNames},
#' \code{setTrackHeight}, \code{showTrackLabels} and \code{saveToSVG} are
#' igvShiny's S4 generics, re-exported by igvR with a method for the igvR
#' class. On the widget transport (\code{options(igvR.transport = "widget")})
#' they send igvShiny's own messages.
#'
#' @importFrom igvShiny zoomIn zoomOut getTrackNames setTrackHeight showTrackLabels saveToSVG
#' @export zoomIn zoomOut getTrackNames setTrackHeight showTrackLabels saveToSVG
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    zoomOut(igv)
#' }
#'
setMethod("zoomOut", "igvR", function(session, id) {
  .noViewerId(id, "zoomOut")
  .widgetOrBrowserViz(session, function(tr) igvShiny::zoomOut(tr$session, tr$id),
                      "zoomOut", "")
})

#----------------------------------------------------------------------------------------------------
#' zoom the genome view in by a factor of 2
#'
#' @rdname zoomIn
#' @aliases zoomIn
#'
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id not used by igvR (an igvR object is bound to one viewer); leave it out
#'
#' @return  \code{""}; on the widget transport invisibly, once the request is sent
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    zoomIn(igv)
#' }
#'
setMethod("zoomIn", "igvR", function(session, id) {
  .noViewerId(id, "zoomIn")
  .widgetOrBrowserViz(session, function(tr) igvShiny::zoomIn(tr$session, tr$id),
                      "zoomIn", "")
})

# an igvR object is bound to one viewer: igvShiny's `id` must stay unused
.noViewerId <- function(id, name) {
  if (!missing(id))
    stop(sprintf("an igvR object is bound to one viewer: call %s(igv) without id", name),
         call. = FALSE)
}

# widget transport: run send(tr) and return "" invisibly; default
# BrowserViz transport: send cmd with payload and wait for the reply
.widgetOrBrowserViz <- function(obj, send, cmd, payload) {
  if (!is.null(.widgetTransport(obj))) {
    send(.widgetTransportRequired(obj))
    return(invisible(""))
  }
  .browserVizRequest(obj, cmd, payload)
}

.browserVizRequest <- function(obj, cmd, payload) {
  send(obj, list(cmd = cmd, callback = "handleResponse", status = "request",
                 payload = payload))
  while (!browserResponseReady(obj)) {
    service(100)
  }
  getBrowserResponse(obj)
}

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
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    setTrackClickFunction(igv, list(arguments = "track, popoverData",
#'                                    body = "return 'clicked';"))
#' }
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
#' (the Track classes are re-exported from igvShiny)
#' @param deleteTracksOfSameName logical, default TRUE
#' @return  ""
#'
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' the track is handed to \code{igvShiny::loadTrack(tr$session, tr$id, track,
#' deleteTracksOfSameName = ...)}, which sends igvShiny's own message to the
#' igvShiny.js handler of the track's class; like igvShiny's senders this does
#' not wait for the browser to finish rendering. Types igvShiny cannot load
#' through the transport raise a clear error naming the type: a url
#' \code{VariantTrack} (igvShiny has no browser handler for url vcf tracks)
#' and MotifDb-named annotation elements (motif logo popups arrive in a later
#' stage). GWAS tracks are mapped onto igvShiny's \code{loadGwasTrack} /
#' \code{loadGwasTrackFlexibleSource} messages.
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
  # M2 stage 4: on the widget path, hand the track to igvShiny's loadTrack
  # (the Track classes are igvShiny's now). The default BrowserViz path
  # below keeps the old message protocol.
  # a GFF3Track with neither a table nor a url would hand both browsers an
  # empty source after removing the same-name track
  if (is(track, "GFF3Track") && NROW(track@tbl) == 0 &&
      !isTRUE(nzchar(track@url) && !is.na(track@url)))
    stop("displayTrack: a GFF3Track needs a table or a url")
  if (!is.null(.widgetTransport(obj)))
    return(.widgetDisplayTrack(obj, track, deleteTracksOfSameName))

  # branch and dispatch on the above 3 values

  track.info <- trackInfo(track)
  track.info$trackType <- tolower(track.info$trackType)

  .log("--- igvR::displayTrack, track.info")
  .log(track.info)


  # pick the helper first, so an unsupported track errors before the
  # same-name track is removed
  displayName <- with(
    track.info,
    if (trackType == "variant" && source %in% c("file", "url") && fileFormat == "vcf")
      ".displayVariantTrack"
    else if (trackType == "annotation" && source == "file" && fileFormat == "bed")
      ".displayAnnotationTrack"
    else if (trackType == "quantitative" && source == "file" && fileFormat == "bedGraph")
      ".displayQuantitativeTrack"
    else if (trackType == "genomicalignment" && source == "file" && fileFormat == "bam")
      ".displayAlignmentTrack"
    else if (trackType == "remotealignment" && source == "url" && fileFormat == "bam")
      ".displayRemoteAlignmentTrack"
    else if (trackType == "pairedendannotation" && source == "file" && fileFormat == "bedpe")
      ".displayBedpeInteractionsTrack"
    else if (trackType == "gwas" && source == "file" && fileFormat == "gwas")
      ".displayGWASTrack"
    else if (trackType == "gwas" && source == "url" && fileFormat == "gwas")
      ".displayGWASUrlTrack"
    else if (trackType == "annotation" && fileFormat == "gff3")
      ".displayGFF3Track"
    else if (trackType == "alignment" && source == "url" && fileFormat == "cram")
      ".displayCramTrack"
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

  # the helper's class and, for GFF3, its data source are checked here
  # too, so a track the helper would reject leaves the old one in place
  required <- c(.displayVariantTrack = "VariantTrack",
                .displayAnnotationTrack = "igvAnnotationTrack",
                .displayQuantitativeTrack = "QuantitativeTrack",
                .displayAlignmentTrack = "GenomicAlignmentTrack",
                .displayRemoteAlignmentTrack = "RemoteAlignmentTrack",
                .displayBedpeInteractionsTrack = "BedpeInteractionsTrack",
                .displayGWASTrack = "GWASTableTrack",
                .displayGWASUrlTrack = "GWASUrlTrack",
                .displayGFF3Track = "GFF3Track",
                .displayCramTrack = "CramTrack")[[displayName]]
  if (!is(track, required))
    stop(sprintf("displayTrack: a %s track needs a %s object, got %s",
                 track.info$trackType, required, class(track)[1]))
  if (is(track, "GFF3Track") && NROW(track@tbl) == 0 &&
      !(isTRUE(!is.na(track@url)) && grepl("^https?://", track@url)))
    stop("displayTrack: a GFF3Track needs a table or an http(s) url")

  if (deleteTracksOfSameName)
    removeTracksByName(obj, track@trackName)
  get(displayName)(obj, track)

  while (!browserResponseReady(obj)) {
    service(100)
  }

  invisible(getBrowserResponse(obj))


}) # displayTrack
#----------------------------------------------------------------------------------------------------
# M2 stage 4: the widget path of displayTrack. The track classes are
# igvShiny's, so its loadTrack() is the loader: it builds the payload with
# the class's builder, writes any file into igvShiny's shared tracks root
# (the fake session's sendCustomMessage relocates it into this object's
# own tracks directory, R/transport.R .transportRelocateFiles) and sends
# the igvShiny.js message. Types igvShiny's loadTrack cannot serve through
# this transport error here, naming the type and the missing feature.
.widgetDisplayTrack <- function(obj, track, deleteTracksOfSameName) {
  tr <- .widgetTransportRequired(obj)
  if (!is(track, "Track"))
    stop("displayTrack: track must be a Track object (igvShiny's classes, re-exported by igvR)")
  .log("--- igvR::displayTrack (widget), class: %s", class(track)[1])

  # user-given urls must be http(s): a "tracks/..." or other relative url
  # has no meaning outside a Shiny app, and refusing it HERE, before the
  # loader, keeps the same-name track (removal goes first) and avoids the
  # transport mistaking it for one of its own files
  urlSlots <- list(RemoteAlignmentTrack = c("bamUrl", "bamIndex"),
                   CramTrack = c("cramUrl", "indexUrl"),
                   GFF3Track = c("url", "indexURL"),
                   GWASUrlTrack = "coreObject")
  for (cls in names(urlSlots)) {
    if (!is(track, cls)) next
    # a table-backed GFF3 track ignores its url slots (as igvShiny does)
    if (cls == "GFF3Track" && NROW(track@tbl) > 0) next
    urls <- unlist(lapply(urlSlots[[cls]], function(sl) methods::slot(track, sl)))
    urls <- urls[!is.na(urls) & nzchar(urls)]
    bad <- urls[!grepl("^https?://", urls, ignore.case = TRUE)]
    if (length(bad))
      stop(sprintf(paste0("url '%s' is not supported on the widget transport: ",
                          "give an http(s) url or a local-file track"), bad[1]),
           call. = FALSE)
  }

  # a url VariantTrack: igvShiny's loadTrack refuses it (no browser
  # handler for url vcf tracks yet, m1 Q10 / m2 stage 5)
  if (is(track, "VariantTrack") && is.null(track@vcf.obj))
    stop("VariantTrack from a url is not supported on the widget transport: ",
         "igvShiny has no browser handler for url vcf tracks (later stage)")

  # motif-logo names need the popup hook of a later stage; the default
  # path renders them as png images served from its own webserver
  if (is(track, "DataFrameAnnotationTrack") && !is(track, "BedpeInteractionsTrack") &&
      "name" %in% colnames(track@coreObject) &&
      any(grepl("MotifDb:", track@coreObject$name, ignore.case = TRUE)))
    stop("MotifDb-named annotation elements are not supported on the widget transport: ",
         "motif logo popups need an igvShiny popover hook (later stage)")

  # GWAS: igvShiny's loadTrack methods only cover its own (standalone)
  # GWASTrack class; igvR's GWASTableTrack/GWASUrlTrack map onto igvShiny's
  # GWAS loaders, which send the same loadGwasTrack(FlexibleSource) shape
  if (is(track, "GWASTableTrack"))
    return(.widgetDisplayGWASTableTrack(tr, track, deleteTracksOfSameName))
  if (is(track, "GWASUrlTrack"))
    return(.widgetDisplayGWASUrlTrack(tr, track, deleteTracksOfSameName))

  igvShiny::loadTrack(tr$session, tr$id, track,
                      deleteTracksOfSameName = deleteTracksOfSameName)
  invisible("")
} # .widgetDisplayTrack

# GWASTableTrack on the widget path: the message igvShiny's
# display(GWASTrack) sends for a local table ("loadGwasTrackFlexibleSource",
# dataMode "local.url"). The table is written into this object's own tracks
# directory directly (the shared-root write of igvShiny's GWASTrack
# constructor has no session to register cleanup with); the "tracks/..."
# value then passes .transportRelocateFiles unchanged.
.widgetDisplayGWASTableTrack <- function(tr, track, deleteTracksOfSameName) {
  path <- tempfile(tmpdir = tr$tracksDir, fileext = ".gwas")
  write.table(track@coreObject, sep = "\t", row.names = FALSE, quote = FALSE,
              file = path)
  if (deleteTracksOfSameName)
    removeTracksByName(tr$session, tr$id, track@trackName)
  config <- list(elementID = tr$id,
                 trackName = track@trackName,
                 dataMode = "local.url",
                 dataUrl = file.path("tracks", basename(path)),
                 columns = list(chromosome = track@chrom.col,
                                position = track@pos.col,
                                value = track@pval.col),
                 trackHeight = track@height,
                 autoscale = track@autoscale,
                 min = track@min,
                 max = track@max)
  if (length(track@colorTable) > 0)
    config$colorTable <- track@colorTable
  tr$session$sendCustomMessage("loadGwasTrackFlexibleSource", config)
  invisible("")
} # .widgetDisplayGWASTableTrack

# GWASUrlTrack on the widget path: same message igvShiny's
# display(GWASTrack) sends for a remote table
# ("loadGwasTrackFlexibleSource", dataMode "remote.url"); built from the
# igvR slots, no file is written and no url is fetched here.
.widgetDisplayGWASUrlTrack <- function(tr, track, deleteTracksOfSameName) {
  if (deleteTracksOfSameName)
    removeTracksByName(tr$session, tr$id, track@trackName)
  config <- list(elementID = tr$id,
                 trackName = track@trackName,
                 dataMode = "remote.url",
                 dataUrl = track@coreObject,
                 columns = list(chromosome = track@chrom.col,
                                position = track@pos.col,
                                value = track@pval.col),
                 trackHeight = track@height,
                 autoscale = track@autoscale,
                 min = track@min,
                 max = track@max)
  if (length(track@colorTable) > 0)
    config$colorTable <- track@colorTable
  tr$session$sendCustomMessage("loadGwasTrackFlexibleSource", config)
  invisible("")
} # .widgetDisplayGWASUrlTrack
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
  # M2 stage 4: the class was renamed GWASTableTrack (igvShiny has its own,
  # different GWASTrack); slots and message are unchanged
  stopifnot("GWASTableTrack" %in% is(track))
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

  temp.filename <- NA_character_
  # the table wins over a url when both are given, as in igvShiny's
  # GFF3Track (sourceType "url" only when the table is empty)
  if (NROW(track@tbl) == 0 && !is.na(track@url) && grepl("^http", track@url)) {
    payload$dataURL <- track@url
    # an absent index must reach igvApp.js as "", never null
    payload$indexURL <- if (is.na(track@indexURL)) "" else track@indexURL
  }

  if (NROW(track@tbl) > 0) {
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
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id the state when given positionally, \code{showTrackLabels(igv, FALSE)};
#' leave it out when passing \code{newState = }
#' @param newState logical, either TRUE or FALSE
#'
#' @return  \code{""}, invisibly
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showTrackLabels(igv, FALSE)
#'    showTrackLabels(igv, TRUE)
#' }
#'
setMethod("showTrackLabels", "igvR", function(session, id, newState) {
  newState <- .positionalArg(id, newState, "newState")
  res <- .widgetOrBrowserViz(
      session, function(tr) igvShiny::showTrackLabels(tr$session, tr$id, newState),
      "showTrackLabels", list(newState = newState))
  invisible(res)
})

#----------------------------------------------------------------------------------------------------
#' Get the names of all the tracks currently displayed in igv
#'
#' @rdname getTrackNames
#' @aliases getTrackNames
#'
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id not used by igvR (an igvR object is bound to one viewer); leave it out
#' @param requestId not used by igvR (it numbers its own requests); leave it out
#'
#' @return A character vector
#'
#' @details On the widget transport the names come from igvShiny's
#' getTrackNames handler, after the track loads and removals already sent;
#' unnamed views (the ideogram, the ruler) are left out. The wait is bounded
#' by \code{getOption("igvR.timeout", 30)}.
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg19")
#'    getTrackNames(igv) # "Gencode v18"
#'    }
setMethod("getTrackNames", "igvR", function(session, id, requestId = NULL) {
  .noViewerId(id, "getTrackNames")
  if (!is.null(requestId))
    stop("igvR numbers its own requests: call getTrackNames(igv) without requestId",
         call. = FALSE)
  if (!is.null(.widgetTransport(session))) {
    x <- .igvShinyRequest(session, "getTrackNames", "trackNamesReply")$trackNames
    return(as.character(unlist(x)))
  }
  .browserVizRequest(session, "getTrackNames", "")
})

#----------------------------------------------------------------------------------------------------
#' Remove named tracks
#'
#' @rdname removeTracksByName
#' @aliases removeTracksByName
#'
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id the track names when given positionally,
#' \code{removeTracksByName(igv, "GENES")}; leave it out when passing \code{trackNames = }
#' @param trackNames a character vector
#'
#' @return \code{""}: on the default BrowserViz transport once the browser
#' acknowledges the removal, on the widget transport (invisibly) once the request is sent
#'
#' @details On the widget transport (\code{options(igvR.transport = "widget")})
#' the names are sent to igvShiny's removeTracksByName handler (message
#' \code{list(trackNames = trackNames, elementID = "igvR")}); like igvShiny's
#' own sender this does not wait for a reply. Returns "" (invisible).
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
#'      # bulk removal of the remaining tracks
#'      #----------------------------------------
#'    removeTracksByName(igv, c("track.1", "track.3"))
#'    }
setMethod("removeTracksByName", "igvR", function(session, id, trackNames) {
  obj <- session
  trackNames <- .positionalArg(id, trackNames, "trackNames")
  # M2 stage 3: on the widget path, send the SAME message igvShiny's
  # removeTracksByName ANY method sends (m2-ref/igvShiny/R/igvShiny.R:574):
  # type "removeTracksByName", list(trackNames = ..., elementID = id).
  if (!is.null(.widgetTransport(obj))) {
    tr <- .widgetTransportRequired(obj)
    tr$session$sendCustomMessage("removeTracksByName",
                                 list(trackNames = as.vector(unclass(trackNames)),
                                      elementID = tr$id))
    return(invisible(""))
  }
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

#' Set the height of a named track
#'
#' @rdname setTrackHeight
#' @aliases setTrackHeight
#'
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id the track name when given positionally,
#' \code{setTrackHeight(igv, "GENES", 200)}; leave it out when passing \code{trackName = }
#' @param trackName a character string (or the height, when the name is given positionally)
#' @param newHeight integer, in pixels
#'
#' @return \code{""}; on the widget transport invisibly, once the request is sent
#'
#' @seealso getTrackNames
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    tbl <- data.frame(chrom = "chr5", start = 88883100, end = 88883150,
#'                      name = "a", stringsAsFactors = FALSE)
#'    displayTrack(igv, DataFrameAnnotationTrack("demo", tbl))
#'    setTrackHeight(igv, "demo", 150)
#' }
#'
setMethod("setTrackHeight", "igvR", function(session, id, trackName, newHeight) {
  # igvShiny's generic is (session, id, trackName, newHeight); igvR is
  # called as (igv, trackName, newHeight), positionally or by name
  if (!missing(id)) {
    if (!missing(trackName) && missing(newHeight)) {
      # (igv, "GENES", 120) puts the height in trackName;
      # (igv, 120, trackName = "GENES") puts it in id: reversed only when
      # id is the number and trackName is not
      if (is.numeric(id) && !is.numeric(trackName)) {
        newHeight <- id
      } else {
        newHeight <- trackName
        trackName <- id
      }
    } else if (missing(trackName) && !missing(newHeight)) {
      trackName <- id
    } else {
      stop("give trackName and newHeight once each: setTrackHeight(igv, trackName, newHeight)",
           call. = FALSE)
    }
  } else if (missing(trackName) || missing(newHeight)) {
    stop("give trackName and newHeight once each: setTrackHeight(igv, trackName, newHeight)",
         call. = FALSE)
  }
  .widgetOrBrowserViz(
      session,
      function(tr) igvShiny::setTrackHeight(tr$session, tr$id, trackName, newHeight),
      "setBrowserTrackHeight", list(trackName = trackName, newHeight = newHeight))
})

#----------------------------------------------------------------------------------------------------
#' Get entire igv browser image in svg
#'
#' @rdname saveToSVG
#' @aliases saveToSVG
#'
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param requestId not used by igvR (it numbers its own requests); leave it out
#' @param id character string, the name of the file to which the svg text will
#' be written: \code{saveToSVG(igv, "view.svg")}. igvShiny's generic has no
#' \code{filename} argument, so the file name is given positionally (or as \code{id = })
#'
#' @return A character string: the number of characters written, and the file
#'
#' @details On the widget transport the SVG comes from igvShiny's saveToSVG
#' handler, after the track loads and removals already sent; the file is
#' written here, in R. The wait is bounded by \code{getOption("igvR.timeout", 30)}.
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setGenome(igv, "hg38")
#'    showGenomicRegion(igv, "MEF2C")
#'    saveToSVG(igv, tempfile(fileext = ".svg"))
#' }
#'
setMethod("saveToSVG", "igvR", function(session, id, requestId = NULL) {
  if (missing(id))
    stop("give the file name: saveToSVG(igv, filename)", call. = FALSE)
  if (!is.null(requestId))
    stop("igvR numbers its own requests: call saveToSVG(igv, filename) without requestId",
         call. = FALSE)
  filename <- id
  if (!is.null(.widgetTransport(session))) {
    svgText <- .igvShinyRequest(session, "saveToSVG", "svgReply")$svg
    if (!is.character(svgText) || length(svgText) != 1L || is.na(svgText))
      stop("the browser could not render the view as SVG", call. = FALSE)
  } else {
    svgText <- .browserVizRequest(session, "getSVG", "")
  }
  file <- file(filename)
  write(svgText, file)
  close(file)
  sprintf("%d characters written to %s", nchar(svgText), filename)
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
