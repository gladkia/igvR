#' @importFrom methods new is
#' @import BiocGenerics
#' @import httpuv
#' @import GenomicRanges
#' @import GenomicAlignments
#' @import VariantAnnotation
#' @importFrom utils write.table
#'
#' @name igvR-class
#' @rdname igvR-class
#' @exportClass igvR

.igvR <- setClass(
  "igvR",
  representation = representation(widgetTransport = "environment"),
  prototype = prototype(widgetTransport = new.env(parent = emptyenv()))
)


#----------------------------------------------------------------------------------------------------
# the widget transport handle of an igvR object, or NULL on a bare
# (unconnected) object. A CLOSED handle is still returned: callers that
# need a live transport use .widgetTransportOpen / .widgetTransportRequired.
.widgetTransport <- function(obj) {
  obj@widgetTransport$transport
} # .widgetTransport

# the live (open) widget transport, or NULL
.widgetTransportOpen <- function(obj) {
  tr <- .widgetTransport(obj)
  if (is.null(tr) || isTRUE(tr$closed)) NULL else tr
} # .widgetTransportOpen

# constructor: an httpuv server on a random port serves the igvShiny
# widget page plus the transport shim. The genome is igv.js's default
# ("hg38"); setGenome/setCustomGenome re-render it. Local genome files,
# when given, are handed to the transport, which serves them from its
# own tracks directory.
.igvRWidget <- function(title, quiet, genomeOptions = NULL) {
  if (is.null(genomeOptions))
    genomeOptions <- parseAndValidateGenomeSpec("hg38", initialLocus = "all")
  # open = TRUE: .startTransport opens getOption("viewer", utils::browseURL)
  # and closes the server again if the viewer throws.
  tr <- .startTransport(genomeOptions, id = "igvR", title = title, open = TRUE)
  env <- new.env(parent = emptyenv())
  env$transport <- tr
  env$counter <- 0L
  env$title <- title
  .igvR(widgetTransport = env)
} # .igvRWidget

#----------------------------------------------------------------------------------------------------
# widget replies: the shim answers a request by posting an input
# named browserResponse.<id>. .waitForInput pumps httpuv (with a timeout,
# R1) until it arrives and returns it.
.widgetRequest <- function(obj, cmd, payload) {
  tr <- .widgetTransportOpen(obj)
  if (is.null(tr))
    stop("the widget transport is closed")
  env <- obj@widgetTransport
  env$counter <- env$counter + 1L
  id <- as.character(env$counter)
  tr$session$sendCustomMessage("igvR",
                               list(cmd = cmd, id = id, payload = payload))
  name <- paste0("browserResponse.", id)
  value <- .waitForInput(tr, name)
  rm(list = name, envir = tr$inputs)
  value
} # .widgetRequest

#----------------------------------------------------------------------------------------------------
# the widget transport handle, erroring when it is missing or closed.
.widgetTransportRequired <- function(obj) {
  tr <- .widgetTransportOpen(obj)
  if (is.null(tr))
    stop("the widget transport is closed")
  tr
} # .widgetTransportRequired

#----------------------------------------------------------------------------------------------------
# igvR() returns before its page connects, so a script that calls
# setGenome() right away would find no page and open a second tab. Wait
# (bounded) for a page that has never connected yet; a page that came and
# went (tab closed) is not waited for.
.pageConnected <- function(tr, wait = getOption("igvR.pageWait", 10)) {
  # once per transport: a viewer that never opens a page (no browser)
  # must not add the wait to every later setGenome()
  if (!isTRUE(tr$pageWaited)) {
    tr$pageWaited <- TRUE
    deadline <- Sys.time() + wait
    while (is.null(tr$getWs()) && !tr$everConnected() &&
           Sys.time() < deadline)
      httpuv::service(50)
  }
  !is.null(tr$getWs())
} # .pageConnected

#----------------------------------------------------------------------------------------------------
# Did the tab act on the navigate frame? A page that leaves closes its old
# socket at once, even while the new page still loads; a page on the new
# transport counts too. Some viewers keep the page in place (Positron's
# Viewer ignores location.replace from inside its frame): then, after
# `wait` seconds, the new URL is opened in the viewer as before IGVS-57.
# Returns TRUE when the caller should open the viewer; the caller records
# that choice BEFORE the viewer call, so a rollback during the call still
# knows the viewer was used. A non-finite wait never falls back (the test
# harness default).
# ponytail: a page that receives the frame, keeps its old socket past
# `wait` and follows later ends up as a second page on the new transport
# (the latest socket takes commands). Not seen live; distinct URLs per
# attempt would fix it.
.pageStayed <- function(old, tr, wait = getOption("igvR.navWait", 3)) {
  if (!is.finite(wait))
    return(FALSE)
  deadline <- Sys.time() + wait
  while (!is.null(old$getWs()) && !tr$everConnected() &&
         Sys.time() < deadline)
    httpuv::service(20)
  if (is.null(old$getWs()) || tr$everConnected())
    return(FALSE)
  .log("igvR: the page did not follow; opening %s in the viewer", tr$url)
  old$dropQueued("navigate")
  TRUE
} # .pageStayed

#----------------------------------------------------------------------------------------------------
# Rollback of a failed setGenome(): bring a connected tab back to the old
# URL. The tab may be on either socket, or between the two, and may move
# while we pump, so both sockets are checked on every turn and the back
# frame goes once to each that shows up. A forward frame still queued for
# a page that never took it is dropped, or a reopened old page would drain
# it and jump to the closed new server. The search runs `wait` seconds,
# cut to `flush` once the new socket got the frame; a tab on neither
# socket at the end is lost, and the old URL opens in the viewer again.
# The returned page shows the old genome afresh: locus and tracks of the
# old session are not replayed (IGVS-57, accepted).
.sendTabBack <- function(old, tr, wait = 2, flush = 0.3) {
  old$dropQueued("navigate")
  back <- list(url = old$url)
  sent <- c(new = FALSE, old = FALSE)
  deadline <- Sys.time() + wait
  repeat {
    if (!sent[["new"]] && !is.null(tr$getWs())) {
      tr$session$sendCustomMessage("navigate", back)
      sent[["new"]] <- TRUE
    }
    if (!sent[["old"]] && !is.null(old$getWs())) {
      old$session$sendCustomMessage("navigate", back)
      sent[["old"]] <- TRUE
    }
    # only the new socket ends the search early: a frame sent to the old
    # one may reach a page that is already leaving for the new URL
    if (sent[["new"]] && deadline > Sys.time() + flush)
      deadline <- Sys.time() + flush
    if (Sys.time() >= deadline)
      break
    httpuv::service(20)
  }
  if (!sent[["new"]] && is.null(old$getWs()))
    getOption("viewer", utils::browseURL)(old$url)
  invisible(sent)
} # .sendTabBack

#----------------------------------------------------------------------------------------------------
# Re-render the widget with a new genome spec. Design: start a NEW
# transport for the spec (igvShiny has no "change genome" message; its
# own apps re-render the widget with new genomeOptions), wait for the
# new page to report igvReady (bounded by getOption("igvR.timeout", 30)),
# then close the old transport. IGVS-57: when a page is connected to the
# old transport, THAT tab is told to load the new URL over its websocket
# (the shim's "navigate" handler); a new tab/viewer opens only when no
# page is connected. The igvR object is kept: its widgetTransport slot
# (an environment, shared by all copies of the object) points at the new
# transport as soon as it exists, so the page can connect while the wait
# runs. On any failure the old transport is restored, live and untouched;
# a tab that already moved is sent back to the old URL. Custom localFiles
# genome files are copied into the NEW transport's own tracks directory
# by .startTransport. Returns the new transport. The live state travels
# in the shared widgetTransport environment slot: S4 objects are copied
# on modification, so slot assignment here could not update the caller's
# object.
.widgetSetGenome <- function(obj, genomeOptions) {
  old <- .widgetTransportRequired(obj)
  env <- obj@widgetTransport
  title <- if (is.null(env$title)) "igvR" else env$title
  connected <- .pageConnected(old)
  tr <- .startTransport(genomeOptions, id = "igvR", title = title,
                        open = !connected)
  # on.exit, not tryCatch: an interrupt (Esc, Ctrl-C) during the wait must
  # roll back too
  done <- FALSE
  viaViewer <- FALSE
  on.exit(if (!done) {
    # best effort: neither a second Esc nor an error from a callback run
    # by the pump may skip the cleanup below
    back <- function() {
      if (viaViewer)
        getOption("viewer", utils::browseURL)(old$url)
      else if (connected)
        .sendTabBack(old, tr)
    }
    tryCatch(back(), interrupt = function(e) NULL, error = function(e) NULL)
    tr$close()
    env$transport <- old
  })
  env$transport <- tr
  if (connected) {
    .log("igvR: navigating the connected page to %s", tr$url)
    old$session$sendCustomMessage("navigate", list(url = tr$url))
    if (.pageStayed(old, tr)) {
      viaViewer <- TRUE
      getOption("viewer", utils::browseURL)(tr$url)
    }
  }
  .waitForInput(tr, "igvReady")
  done <- TRUE
  old$close()
  tr
} # .widgetSetGenome

# custom-genome arguments -> igvShiny genome spec. Remote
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

# the displayed region, as a chromLoc string ("" for a reply without
# one); igvShiny answers after the searches already issued.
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
# getTrackNames, setTrackHeight, showTrackLabels, saveToSVG and
# setTrackClickFunction: the S4 generics come from igvShiny (dispatch on
# `session`); igvR only adds methods for its class, so attaching igvShiny
# no longer masks them.
setGeneric("displayTrack", signature = "obj", function(obj, track, deleteTracksOfSameName = TRUE)
  standardGeneric("displayTrack"))
setGeneric("enableMotifLogoPopups", signature = "obj", function(obj, status)
  standardGeneric("enableMotifLogoPopups"))
# setBrowserWindowTitle and closeWebSocket were BrowserViz generics until
# M2 stage 7; igvR defines them itself now (same argument names), so
# setBrowserWindowTitle(igv, "x") and closeWebSocket(igv) keep working.
#' @rdname setBrowserWindowTitle
#' @export
setGeneric("setBrowserWindowTitle", signature = "obj", function(obj, newTitle)
  standardGeneric("setBrowserWindowTitle"))
#' @rdname closeWebSocket
#' @export
setGeneric("closeWebSocket", signature = "obj", function(obj)
  standardGeneric("closeWebSocket"))
#nolint end
#----------------------------------------------------------------------------------------------------
#' Create an igvR object
#'
#' @description
#' The igvR class provides an R interface to igv.js, a rich, interactive, full-featured, javascript
#' browser-based genome browser. igvR renders igvShiny's htmlwidget: \code{igvR()} starts a local
#' web server on a random port, serves the widget page and opens it in the RStudio/Positron Viewer
#' or the default browser, with a WebSocket connection between R and the page. After specifying
#' the reference genome, any number of genome tracks may be created, displayed, and navigated.
#'
#' @rdname igvR-class
#'
#' @param portRange deprecated and ignored: the port is chosen at random. Will be removed in the
#'   next release
#' @param host deprecated and ignored: the server always binds 127.0.0.1. Will be removed in the
#'   next release
#' @param title Used for the web browser window, "igvR" by default
#' @param browserFile deprecated and ignored: the page is igvShiny's widget, served by igvR itself.
#'   Will be removed in the next release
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
igvR <- function(portRange = NULL,
                 host = NULL,
                 title = "igvR",
                 browserFile = NULL,
                 quiet = TRUE) {
  .igvR.logState$quiet <- quiet

  # M2 stage 7: the BrowserViz transport was removed; asking for it is an
  # error. Any other value of the option is ignored (widget is the only
  # transport).
  if (identical(getOption("igvR.transport"), "browserviz"))
    stop("the BrowserViz transport was removed in this version of igvR; ",
         "igvR renders the igvShiny widget")

  # M2 stage 6/7: BrowserViz-only arguments are deprecated; ONE message
  # names all supplied ones. The port is chosen at random.
  deprecated <- c(portRange = !missing(portRange), host = !missing(host),
                  browserFile = !missing(browserFile))
  if (any(deprecated))
    message(sprintf("%s ignored: the port is chosen at random; these arguments will be removed in the next release",
                    toString(names(deprecated)[deprecated])))

  .igvRWidget(title, quiet)
} # igvR: constructor
#----------------------------------------------------------------------------------------------------
#' Set the browser window (page) title
#'
#' @rdname setBrowserWindowTitle
#' @aliases setBrowserWindowTitle,igvR-method
#'
#' @description The shim in the page sets the page's \code{document.title}.
#'
#' @param obj An object of class igvR
#' @param newTitle character string, the new window title
#'
#' @return An empty string (invisible), the browser's reply
#'
#' @export
setMethod("setBrowserWindowTitle", "igvR", function(obj, newTitle) {
  res <- .widgetRequest(obj, "setWindowTitle", list(title = newTitle))
  # setGenome() re-renders the page with env$title; without this the
  # new page goes back to the title igvR() was given
  env <- obj@widgetTransport
  env$title <- newTitle
  invisible(res)
}) # setBrowserWindowTitle

#----------------------------------------------------------------------------------------------------
#' Close the igvR browser connection
#'
#' @rdname closeWebSocket
#' @aliases closeWebSocket,igvR-method
#'
#' @description Stops the httpuv server, closes the WebSocket and removes
#' the object's site and tracks directories. Calling it again is a no-op.
#'
#' @param obj An object of class igvR
#'
#' @return The igvR object (invisible)
#'
#' @export
setMethod("closeWebSocket", "igvR", function(obj) {
  tr <- obj@widgetTransport$transport
  if (is.null(tr))
    return(invisible(obj))
  tr$close()
  invisible(obj)
}) # closeWebSocket
#----------------------------------------------------------------------------------------------------
#' Print a short summary of an igvR object
#'
#' @rdname show-igvR
#' @aliases show,igvR-method
#'
#' @description Prints the transport state: not started, open (with its
#' port) or closed. The page URL is not printed: it carries the session token.
#'
#' @param object An object of class igvR
#'
#' @return \code{NULL} (invisible), called for the printed summary
#'
#' @importFrom methods show
#' @export
#'
#' @examples
#' show(methods::new("igvR"))
setMethod("show", "igvR", function(object) {
  tr <- object@widgetTransport$transport
  state <- if (is.null(tr)) "not started" else if (isTRUE(tr$closed)) "closed" else
    sprintf("open on port %d", as.integer(tr$port))
  cat(sprintf("igvR object (igvShiny widget), %s\n", state))
  invisible(NULL)
}) # show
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
#' @details The shim in the page answers the ping; the reply arrives as a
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
  .widgetRequest(obj, "ping", msecDelay)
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
#' @details The widget is re-rendered with the spec from
#' \code{igvShiny::parseAndValidateGenomeSpec()} on a new transport; the old
#' one is closed once the new page reports igvReady, and the igvR object is
#' kept. The open tab moves to the new page. A new tab or viewer page opens
#' when no page is connected, or when the connected page has not left within
#' \code{getOption("igvR.navWait", 3)} seconds (a viewer that keeps its page in
#' place, such as Positron's webview Viewer). The new page then has
#' \code{getOption("igvR.timeout", 30)} seconds to report igvReady. Right after
#' \code{igvR()} the first page may still be loading: it is waited for up to
#' \code{getOption("igvR.pageWait", 10)} seconds. If
#' the switch fails after the tab has moved, the tab returns to the old genome,
#' reloaded: tracks and locus shown before the call are not restored.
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
  if (identical(genomeName, "custom"))
    stop("use setCustomGenome() for a custom genome")
  spec <- igvShiny::parseAndValidateGenomeSpec(genomeName, initialLocus = "all")
  invisible(.widgetSetGenome(obj, spec))
  invisible("")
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
#' @param cytobandURL character string, default NA, a cytoband ideogram file in UCSC format.
#'   Not supported on the widget transport: any value other than NA is an error (see details)
#' @param geneAnnotationName character string, e.g. "Refseq Genes", default NA
#' @param geneAnnotationURL character string, URL or local path of a GFF3 file
#'   (igvShiny loads the annotation as GFF3), default NA. Same kind as fastaURL:
#'   an http(s) URL with remote fasta files, a local path with local ones
#' @param geneAnnotationTrackHeight numeric, pixels, e.g. 500.  default 200
#' @param geneAnnotationTrackColor character string, any legal CSS color, default "darkblue"
#' @param initialLocus character string, e.g. "chr5:88,621,308-89,001,037" or "MEF2C"
#' @param visibilityWindow numeric, number of bases over which to display features, default 1000000
#'
#' @return An empty string, an error message if any of the urls could not be reached
#'
#' @details The genome is specified through \code{igvShiny::parseAndValidateGenomeSpec()}:
#' remote URLs stay remote, local files are served from the object's own tracks
#' directory. The widget is re-rendered as in \code{\link{setGenome}}: the
#' open tab moves to a new transport, the wait is bounded by
#' \code{getOption("igvR.timeout", 30)}, and a switch that fails after the tab
#' has moved returns it to the old genome without its tracks and locus.
#' Arguments igvShiny's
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
#'                    initialLocus = "chr5:88,621,308-89,001,037")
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
  spec <- .widgetCustomGenomeSpec(genomeName, fastaURL, fastaIndexURL,
                                  chromosomeAliasURL, cytobandURL,
                                  geneAnnotationName, geneAnnotationURL,
                                  geneAnnotationTrackHeight,
                                  geneAnnotationTrackColor,
                                  initialLocus, visibilityWindow)
  invisible(.widgetSetGenome(obj, spec))
  invisible("")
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
#' @details This answers from the built-in offerings without a browser round-trip or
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
  igvShiny::get_basic_genomes()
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
#' @details The request goes to igvShiny's getGenomicRegion handler; the wait is bounded
#' by \code{getOption("igvR.timeout", 30)}. The request carries an id and the
#' reply (input \code{currentGenomicRegionReply.igvR}) reports the region after
#' the searches already issued; locuschange events and replies to other
#' requests are ignored.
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
  .genomicRegionFromChromLocString(.widgetGenomicRegion(session))
})

# reply parsing: the browser's chromLoc string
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
#' @details The region is sent to igvShiny's showGenomicRegion handler (message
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
  # the SAME message igvShiny's showGenomicRegion ANY method sends:
  # type "showGenomicRegion", list(region = ..., elementID = id).
  tr <- .widgetTransportRequired(session)
  tr$session$sendCustomMessage("showGenomicRegion",
                               list(region = regionString, elementID = tr$id))
  invisible("")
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
#' @return  \code{""}, invisibly, once the request is sent
#'
#' @details \code{zoomIn}, \code{zoomOut}, \code{getTrackNames},
#' \code{setTrackHeight}, \code{showTrackLabels} and \code{saveToSVG} are
#' igvShiny's S4 generics, re-exported by igvR with a method for the igvR
#' class. They send igvShiny's own messages.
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
  tr <- .widgetTransportRequired(session)
  igvShiny::zoomOut(tr$session, tr$id)
  invisible("")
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
#' @return  \code{""}, invisibly, once the request is sent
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
  tr <- .widgetTransportRequired(session)
  igvShiny::zoomIn(tr$session, tr$id)
  invisible("")
})

# an igvR object is bound to one viewer: igvShiny's `id` must stay unused
.noViewerId <- function(id, name) {
  if (!missing(id))
    stop(sprintf("an igvR object is bound to one viewer: call %s(igv) without id", name),
         call. = FALSE)
}

#----------------------------------------------------------------------------------------------------
#' Specify (supply) the javascript function run on track click event
#'
#' @rdname setTrackClickFunction
#' @aliases setTrackClickFunction
#'
#' @param session An object of class igvR (the generic, shared with igvShiny,
#' names its first argument \code{session})
#' @param id the function when given positionally,
#' \code{setTrackClickFunction(igv, list(...))}; leave it out when passing
#' \code{javascriptFunction = }. It is never used as a viewer id (an igvR
#' object is bound to one viewer)
#' @param javascriptFunction NULL (back to the igv.js default popover), or a
#' 2-element named list: \code{arguments} and \code{body}, each a single
#' string (body non-empty), e.g. \code{list(arguments = "track, popoverData",
#' body = "return '<b>' + track.name + '</b>';")}
#'
#' @return \code{""}, invisibly, once the request is sent
#'
#' @details The page compiles the function with
#' \code{new Function(arguments, body)} and calls it as
#' \code{fn(track, popoverData)}. Its return value decides the popover:
#' \code{undefined} or \code{true} keeps the igv.js default popover, a string
#' becomes the popover HTML, anything else (e.g. \code{false}) shows no
#' popover. \code{NULL} removes the function and restores the default.
#'
#' The function runs in the page with the page's privileges: its body must
#' come from the app author and never be built from end-user input.
#'
#' @importFrom igvShiny setTrackClickFunction
#' @export setTrackClickFunction
#' @export
#'
#' @examples
#' if (interactive()) {
#'    igv <- igvR()
#'    setTrackClickFunction(igv, list(arguments = "track, popoverData",
#'                                    body = "return '<b>' + track.name + '</b>';"))
#'    # back to the default popover:
#'    setTrackClickFunction(igv, NULL)
#' }
#'
setMethod("setTrackClickFunction", "igvR", function(session, id, javascriptFunction) {
  value <- .positionalArg(id, javascriptFunction, "javascriptFunction")
  tr <- .widgetTransportRequired(session)
  igvShiny::setTrackClickFunction(tr$session, tr$id, value)
  # the caller's function (or none) replaced the motif logo popups
  tr$motifPopups <- FALSE
  invisible("")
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
#' @details The track is handed to \code{igvShiny::loadTrack(tr$session, tr$id, track,
#' deleteTracksOfSameName = ...)}, which sends igvShiny's own message to the
#' igvShiny.js handler of the track's class; like igvShiny's senders this does
#' not wait for the browser to finish rendering. A \code{VariantTrack} built
#' from urls is read by igv.js itself, so the host must allow cross-origin
#' requests (CORS).
#' MotifDb-named annotation elements get a motif logo png written into the
#' object's own tracks directory (needs the suggested packages MotifDb and
#' seqLogo); click popups over them are enabled with
#' \code{\link{enableMotifLogoPopups}}. GWAS tracks are mapped onto igvShiny's
#' \code{loadGwasTrack} / \code{loadGwasTrackFlexibleSource} messages.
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
  # a GFF3Track with neither a table nor a url would hand the browser an
  # empty source after removing the same-name track
  if (is(track, "GFF3Track") && NROW(track@tbl) == 0 &&
      !isTRUE(nzchar(track@url) && !is.na(track@url)))
    stop("displayTrack: a GFF3Track needs a table or a url")
  .widgetDisplayTrack(obj, track, deleteTracksOfSameName)
}) # displayTrack
#----------------------------------------------------------------------------------------------------
# the body of displayTrack. The track classes are
# igvShiny's, so its loadTrack() is the loader: it builds the payload with
# the class's builder, writes any file into igvShiny's shared tracks root
# (the fake session's sendCustomMessage relocates it into this object's
# own tracks directory, R/transport.R .transportRelocateFiles) and sends
# the igvShiny.js message. Types igvShiny's loadTrack cannot serve through
# this transport error here, naming the type and the missing feature.
# is(x, "Track") looks the class up by name, finds rtracklayer's "Track" too
# (imported) and prints "Found more than one class "Track" in cache" at every
# displayTrack(); is() with a class object still compares by name and accepts
# rtracklayer's Track. So: the class definition by its package attribute, and
# the package of the Track it extends.
.isIgvShinyTrack <- function(x) {
  if (!isS4(x))
    return(FALSE)
  cl <- class(x)
  pkg <- attr(cl, "package")
  if (identical(as.vector(cl), "Track"))
    return(identical(pkg, "igvShiny"))
  def <- methods::getClassDef(cl, package = pkg)
  ext <- if (!is.null(def)) def@contains[["Track"]]
  # a conditional relation (setIs(test = )) holds only when its test passes, as in is()
  !is.null(ext) && identical(attr(ext@superClass, "package"), "igvShiny") &&
    (ext@simple || isTRUE(ext@test(x)))
}

.widgetDisplayTrack <- function(obj, track, deleteTracksOfSameName) {
  tr <- .widgetTransportRequired(obj)
  if (!.isIgvShinyTrack(track))
    stop("displayTrack: track must be a Track object (igvShiny's classes, re-exported by igvR)")
  .log("--- igvR::displayTrack (widget), class: %s", class(track)[1])

  # a CramTrack naming local files: igv.js reads the cram by range (and the
  # crai whole), so serve both through igvShiny's serveLocalFile (Range 206
  # on this transport's dataobj path), as loadCramTrackFromLocalData does in
  # a Shiny app. The slots then hold transport paths and skip the url check.
  # ponytail: each display registers the files again, a few bytes per call
  # for the transport's life; reuse registrations if that ever matters
  if (is(track, "CramTrack")) {
    paths <- c(track@cramUrl, track@indexUrl)
    isUrl <- grepl("^https?://", paths, ignore.case = TRUE)
    if (!any(isUrl)) {
      notFile <- paths[!utils::file_test("-f", paths)]
      if (length(notFile))
        stop(sprintf("CramTrack: local file '%s' not found", notFile[1]), call. = FALSE)
      track@cramUrl <- igvShiny::serveLocalFile(tr$session, track@cramUrl)
      track@indexUrl <- igvShiny::serveLocalFile(tr$session, track@indexUrl)
      igvShiny::loadTrack(tr$session, tr$id, track,
                          deleteTracksOfSameName = deleteTracksOfSameName)
      return(invisible(""))
    }
    if (!all(isUrl) && utils::file_test("-f", paths[!isUrl]))
      stop("CramTrack: give the cram and its index both as local files or both as urls",
           call. = FALSE)
  }

  # user-given urls must be http(s): a "tracks/..." or other relative url
  # has no meaning outside a Shiny app, and refusing it HERE, before the
  # loader, keeps the same-name track (removal goes first) and avoids the
  # transport mistaking it for one of its own files
  urlSlots <- list(RemoteAlignmentTrack = c("bamUrl", "bamIndex"),
                   CramTrack = c("cramUrl", "indexUrl"),
                   GFF3Track = c("url", "indexURL"),
                   VariantTrack = "vcf.url",   # a list: data and index
                   GWASUrlTrack = "coreObject")
  for (cls in names(urlSlots)) {
    if (!is(track, cls)) next
    # a table-backed GFF3 track ignores its url slots (as igvShiny does)
    if (cls == "GFF3Track" && NROW(track@tbl) > 0) next
    # likewise a VariantTrack holding a VCF object
    if (cls == "VariantTrack" && !is.null(track@vcf.obj)) next
    urls <- unlist(lapply(urlSlots[[cls]], function(sl) methods::slot(track, sl)))
    urls <- urls[!is.na(urls) & nzchar(urls)]
    # a host too: "https://" alone would remove the same-name track for nothing
    bad <- urls[!grepl("^https?://[^/[:space:]]", urls, ignore.case = TRUE)]
    if (length(bad))
      stop(sprintf(paste0("url '%s' is not supported on the widget transport: ",
                          "give an http(s) url or a local-file track"), bad[1]),
           call. = FALSE)
  }

  # motif-logo names: draw each MotifDb pwm as a png into this object's own
  # tracks directory and remember it under the element's name, which stays the
  # label; enableMotifLogoPopups() turns clicks on those elements into popups
  if (is(track, "DataFrameAnnotationTrack") && !is(track, "BedpeInteractionsTrack") &&
      "name" %in% colnames(track@coreObject) &&
      any(grepl("^MotifDb::", track@coreObject$name, ignore.case = TRUE))) {
    elements <- as.character(track@coreObject$name)
    missing <- c("MotifDb", "seqLogo")
    missing <- missing[!vapply(missing, requireNamespace, logical(1), quietly = TRUE)]
    if (length(missing)) {
      message(sprintf("motif logo images not drawn: install the suggested package(s) %s",
                      toString(missing)))
    } else {
      logos <- .writeMotifLogoImages(setdiff(elements, names(tr$motifLogos)),
                                     tr$tracksDir)
      tr$motifLogos <- c(tr$motifLogos, logos)
      # the installed popup function carries the logos known when it was sent
      if (length(logos) && isTRUE(tr$motifPopups))
        .sendMotifLogoFunction(tr)
    }
  }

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
  tr <- .widgetTransportRequired(session)
  igvShiny::showTrackLabels(tr$session, tr$id, newState)
  invisible("")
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
#' @details The names come from igvShiny's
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
  x <- .igvShinyRequest(session, "getTrackNames", "trackNamesReply")$trackNames
  as.character(unlist(x))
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
#' @return \code{""} (invisibly), once the request is sent
#'
#' @details The names are sent to igvShiny's removeTracksByName handler (message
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
  trackNames <- .positionalArg(id, trackNames, "trackNames")
  # the SAME message igvShiny's removeTracksByName ANY method sends:
  # type "removeTracksByName", list(trackNames = ..., elementID = id).
  tr <- .widgetTransportRequired(session)
  tr$session$sendCustomMessage("removeTracksByName",
                               list(trackNames = as.vector(unclass(trackNames)),
                                    elementID = tr$id))
  invisible("")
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
#' @return \code{""}, invisibly, once the request is sent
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
  tr <- .widgetTransportRequired(session)
  igvShiny::setTrackHeight(tr$session, tr$id, trackName, newHeight)
  invisible("")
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
#' @details The SVG comes from igvShiny's saveToSVG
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
  svgText <- .igvShinyRequest(session, "saveToSVG", "svgReply")$svg
  if (!is.character(svgText) || length(svgText) != 1L || is.na(svgText))
    stop("the browser could not render the view as SVG", call. = FALSE)
  file <- file(filename)
  write(svgText, file)
  close(file)
  sprintf("%d characters written to %s", nchar(svgText), filename)
})

#----------------------------------------------------------------------------------------------------
# motif logo pngs: every distinct name matching "^MotifDb::" (case-insensitive)
# names a MotifDb pwm; draw it into dir (the object's own tracks directory).
# Returns the page-relative urls "tracks/<file>.png", named by the element
# names. Unknown motif ids (lookup returns NULL) and other names are left out.
.writeMotifLogoImages <- function(elementNames, dir,
                                  lookup = function(id) MotifDb::MotifDb[[id]]) {
  logos <- character()
  for (name in unique(grep("^MotifDb::", elementNames, ignore.case = TRUE, value = TRUE))) {
    pwm <- lookup(sub("^MotifDb::", "", name, ignore.case = TRUE))
    if (is.null(pwm))
      next
    file <- tempfile(tmpdir = dir, fileext = ".png")
    .drawMotifLogo(pwm, file)
    logos[[name]] <- file.path("tracks", basename(file))
  }
  logos
} # .writeMotifLogoImages

# the track-click function behind enableMotifLogoPopups(): the logo of the
# clicked element's name, else the default popover. igv.js 3.8.4 labels that
# field "Name" in popoverData, so compare lowercased.
.sendMotifLogoFunction <- function(tr) {
  # "{}", not "[]", when there are none: an array owns "length"
  logos <- if (length(tr$motifLogos))
    jsonlite::toJSON(as.list(tr$motifLogos), auto_unbox = TRUE) else "{}"
  body <- paste(
    sprintf("var logos = %s;", logos),
    "var entry = (popoverData || []).find(function(i){",
    "  return typeof i.name === \"string\" && i.name.toLowerCase() === \"name\" &&",
    "    Object.prototype.hasOwnProperty.call(logos, i.value);",
    "});",
    "if (entry) return \"<img src='\" + logos[entry.value] + \"' width='300'/>\";",
    "return undefined;",
    collapse = " ")
  igvShiny::setTrackClickFunction(tr$session, tr$id,
                                  list(arguments = "track, popoverData", body = body))
} # .sendMotifLogoFunction

# one logo, one device: on.exit closes it on success and on a failing draw
.drawMotifLogo <- function(pwm, file) {
  grDevices::png(file, width = 250, height = 250)
  on.exit(grDevices::dev.off(), add = TRUE)
  seqLogo::seqLogo(pwm, xaxis = FALSE, yaxis = FALSE)
} # .drawMotifLogo

#----------------------------------------------------------------------------------------------------
#' turn motif logo popups on or off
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
#' displayTrack() draws those logos into png files served from the object's own
#' tracks directory; this method installs the track-click function that shows
#' them. The suggested packages MotifDb and seqLogo are needed to draw the logos.
#'
#' Limitations:  This method only works after a call to setGenome(igv, "your genome of interest").
#'               It only works with DataFrameAnnotationTrack objects (for now).
#'               \code{setGenome} opens a new page without track-click functions: enable the popups
#'               again after it.  \code{enableMotifLogoPopups(igv, FALSE)} also removes a function
#'               set with \code{setTrackClickFunction}, and igv.js shows its default popover.
#'
#' @rdname enableMotifLogoPopups
#' @aliases enableMotifLogoPopups
#'
#' @param obj An object of class igvR
#' @param status TRUE or FALSE
#'
#' @return \code{""}, invisibly, once the request is sent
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
#'    tbl.regions <- data.frame(chrom = rep("chr5", 3),
#'                              start = c(base.loc, base.loc + 100, base.loc + 250),
#'                              end = c(base.loc + 50, base.loc + 120, base.loc + 290),
#'                              name = element.names,
#'                              score = round(runif(3), 2),
#'                              strand = rep("*", 3),
#'                              stringsAsFactors = FALSE)
#'    track <- DataFrameAnnotationTrack("dataframeTest", tbl.regions,
#'                                      color = "darkGreen", displayMode = "EXPANDED")
#'    displayTrack(igv, track)
#'    enableMotifLogoPopups(igv, TRUE)
#'    }
#'
#' @export
#'
setMethod("enableMotifLogoPopups", "igvR", function(obj, status) {
  checkmate::assert_flag(status)
  if (!status)
    return(setTrackClickFunction(obj, NULL))
  tr <- .widgetTransportRequired(obj)
  .sendMotifLogoFunction(tr)
  tr$motifPopups <- TRUE
  invisible("")
})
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
  # keep the contig name exactly as igv.js reports it: stock genomes already
  # use UCSC names ("chr1"), custom/RefSeq/Ensembl genomes do not, and adding
  # a "chr" prefix invents contigs that do not exist (issue #58)
  chrom <- tokens.0[1]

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
