# M2 stage 3: navigation delegated to igvShiny's handlers on the widget
# path. All browser-free: a recording viewer stands in for the RStudio
# Viewer, a websocket client stands in for the page.
#
# Harness notes (same as test-transport.R):
#  * httpuv is pumped with httpuv::service() and the websocket client's
#    later loop with later::run_now() while waiting.
#  * client$onMessage ADDS handlers, it does not replace them: exactly
#    one handler per client.

skip_if_not_installed("igvShiny")
skip_if_not_installed("httpuv")
skip_if(!nzchar(Sys.which("curl")), "curl not on PATH")

navPumpUntil <- function(cond, seconds = 10) {
  deadline <- Sys.time() + seconds
  while (!isTRUE(cond()) && Sys.time() < deadline) {
    httpuv::service(20)
    later::run_now(0.02)
  }
  isTRUE(cond())
}

navClient <- function(tr) {
  client <- websocket::WebSocket$new(sub("^http", "ws", tr$url),
      headers = c(Origin = sprintf("http://127.0.0.1:%d", tr$port)))
  opened <- new.env(parent = emptyenv())
  opened$flag <- FALSE
  client$onOpen(function(event) opened$flag <- TRUE)
  ok <- navPumpUntil(function() opened$flag)
  if (!ok) stop("test websocket client did not open")
  client
}

# recording viewer: captures every URL opened, opens nothing real
navViewer <- function() {
  seen <- new.env(parent = emptyenv())
  seen$urls <- character(0)
  list(seen = seen, fn = function(url) {
    seen$urls <- c(seen$urls, url)
    invisible(NULL)
  })
}

startNavIgvR <- function() {
  v <- navViewer()
  old <- options(viewer = v$fn)
  obj <- tryCatch(igvR(title = "hermes nav test"),
                  error = function(e) {
                    options(old)
                    stop(e)
                  })
  list(obj = obj, seen = v$seen, restore = function() options(old))
}

closeNavIgvR <- function(w) {
  try(closeWebSocket(w$obj), silent = TRUE)
  w$restore()
}

# curl in the background while this process keeps serving: body to a file
# via -o, the status code to stdout. On Windows the redirected stdout file
# stays locked until curl exits, so the read is retried until it yields the
# three-digit code (or the timeout passes), never done once on first sight.
navCurl <- function(url, timeout = 10) {
  body <- tempfile()
  status <- tempfile()
  system2("curl", c("-s", "--noproxy", "127.0.0.1,localhost", "--path-as-is",
                    "-o", body, "-w", "%{http_code}", url),
          stdout = status, wait = FALSE)
  readOrEmpty <- function(f) {
    tryCatch(suppressWarnings(readLines(f, warn = FALSE)),
             error = function(e) character())
  }
  deadline <- Sys.time() + timeout
  repeat {
    httpuv::service(20)
    code <- readOrEmpty(status)
    if (length(code) && nchar(code[1]) == 3L) break
    if (Sys.time() > deadline) return(list(status = "", body = ""))
  }
  list(status = code[1], body = paste(readOrEmpty(body), collapse = "\n"))
}

navCurlStatus <- function(url) navCurl(url)$status

navCurlBody <- function(url) navCurl(url)$body

sarsNavOptions <- function(initialLocus = "NC_045512.2:1-2000") {
  ex <- system.file("extdata", "sarsGenome", package = "igvShiny")
  skip_if(!nzchar(ex), "igvShiny sarsGenome example data not installed")
  pick <- function(pattern) file.path(ex, list.files(ex, pattern = pattern)[1])
  igvShiny::parseAndValidateGenomeSpec(
      genomeName = "sars", initialLocus = initialLocus,
      stockGenome = FALSE, dataMode = "localFiles",
      fasta = pick("\\.fa$"), fastaIndex = pick("\\.fai$"),
      genomeAnnotation = pick("\\.gff3$"))
}

# the page side of the navigation protocol, played by a websocket client:
# records every frame and answers the requests the way igvShiny.js does,
# list(requestId, <field>) on <prefix>Reply.<elementID>: getGenomicRegion
# with page$region, getTrackNames with page$trackNames, saveToSVG with
# page$svg. page$before frames (stale replies, locuschange events) go out
# before the answer, page$after frames right after it.
navPage <- function(client) {
  page <- new.env(parent = emptyenv())
  page$frames <- list()
  page$raw <- character(0)
  page$region <- "NC_045512.2:1-2000"
  page$trackNames <- c("sars genes", "a")
  page$svg <- "<svg></svg>"
  page$before <- list()
  page$after <- list()
  send <- function(name, value) {
    client$send(as.character(jsonlite::toJSON(
        list(name = name, value = value), auto_unbox = TRUE, null = "null")))
  }
  replies <- list(getGenomicRegion = c("currentGenomicRegionReply.", "region"),
                  getTrackNames = c("trackNamesReply.", "trackNames"),
                  saveToSVG = c("svgReply.", "svg"))
  client$onMessage(function(event) {
    frame <- jsonlite::fromJSON(event$data)
    page$frames[[length(page$frames) + 1L]] <- frame
    page$raw <- c(page$raw, event$data)
    r <- replies[[frame$type]]
    if (!is.null(r)) {
      id <- frame$message$elementID
      for (b in page$before) send(sprintf(b$name, id), b$value)
      if (!isFALSE(page$answer)) {
        value <- list(requestId = frame$message$requestId)
        value[r[2]] <- list(page[[r[2]]])
        send(paste0(r[1], id), value)
      }
      for (b in page$after) send(sprintf(b$name, id), b$value)
    }
  })
  page
}

navFramesOfType <- function(page, type) {
  Filter(function(f) identical(f$type, type), page$frames)
}

#----------------------------------------------------------------------------------------------------
# 1. showGenomicRegion sends the SAME message igvShiny's ANY method sends
# (m2-ref/igvShiny/R/igvShiny.R:498-501): type "showGenomicRegion",
# list(region = ..., elementID = id). No reply is expected.
test_that("widget path: showGenomicRegion sends igvShiny's message verbatim", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)

  expect_identical(withVisible(showGenomicRegion(obj, "NC_045512.2:100-600")),
                   list(value = "", visible = FALSE))
  ok <- navPumpUntil(function() length(navFramesOfType(page, "showGenomicRegion")) == 1L)
  expect_true(ok)
  frame <- navFramesOfType(page, "showGenomicRegion")[[1]]
  expect_identical(frame$message$region, "NC_045512.2:100-600")
  expect_identical(frame$message$elementID, "igvR")
  expect_identical(sort(names(frame$message)), c("elementID", "region"))
  # no shim request/reply frame went out (fire-and-forget message)
  expect_length(navFramesOfType(page, "igvR"), 0L)

  # a list region is converted to the same chromLoc string
  showGenomicRegion(obj, list(chrom = "NC_045512.2", start = 100, end = 600))
  ok <- navPumpUntil(function() length(navFramesOfType(page, "showGenomicRegion")) == 2L)
  expect_true(ok)
  frame <- navFramesOfType(page, "showGenomicRegion")[[2]]
  expect_identical(frame$message$region, "NC_045512.2:100-600")

  # invalid regions error before anything is sent
  expect_error(showGenomicRegion(obj, 42), "chromLoc")
  expect_error(showGenomicRegion(obj, list(chrom = "chr1")), "valid.list")
  expect_length(page$frames, 2L)
})

#----------------------------------------------------------------------------------------------------
# 2. getGenomicRegion requests it from igvShiny's handler (message
# list(elementID = id, requestId), type "getGenomicRegion") and waits for
# the reply on currentGenomicRegionReply.<id>.
# The returned shape is the default path's: .parseChromLocString output.
test_that("widget path: getGenomicRegion waits for currentGenomicRegionReply.igvR", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)
  page$region <- "NC_045512.2:100-600"

  x <- getGenomicRegion(obj)
  expect_type(x, "list")
  expect_identical(sort(names(x)), c("chrom", "end", "start", "string", "width"))
  expect_identical(x$string, "NC_045512.2:100-600")
  expect_identical(x$start, 100L)
  expect_identical(x$end, 600L)
  expect_identical(x$width, 501)
  # the contig name passes through exactly as igv.js reports it (issue #58)
  expect_identical(x$chrom, "NC_045512.2")
  frames <- navFramesOfType(page, "getGenomicRegion")
  expect_length(frames, 1L)
  expect_identical(frames[[1]]$message$elementID, "igvR")
  expect_length(navFramesOfType(page, "igvR"), 0L)

  # comma-formatted replies parse like the default path's
  page$region <- "chr5:88,717,241-88,884,466"
  x <- getGenomicRegion(obj)
  expect_identical(x$chrom, "chr5")
  expect_identical(x$start, 88717241L)
  expect_identical(x$end, 88884466L)
  expect_identical(x$string, "chr5:88,717,241-88,884,466")

  # a stale cached locuschange value is dropped: the wait is satisfied
  # only by the handler's fresh reply
  assign("currentGenomicRegion.igvR", "NC_045512.2:1-2000", envir = tr$inputs)
  page$region <- "NC_045512.2:300-900"
  x <- getGenomicRegion(obj)
  expect_identical(x$string, "NC_045512.2:300-900")
})

test_that("widget path: getGenomicRegion with a requestId ignores stale replies and events", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)
  page$region <- "NC_045512.2:100-600"
  # a late reply to an earlier request and a locuschange event arrive
  # first; neither may pass for the answer
  page$before <- list(
      list(name = "currentGenomicRegionReply.%s",
           value = list(requestId = 99L, region = "NC_045512.2:1-2000")),
      list(name = "currentGenomicRegion.%s", value = "NC_045512.2:5-50"))
  x <- getGenomicRegion(obj)
  expect_identical(x$string, "NC_045512.2:100-600")
  y <- getGenomicRegion(obj)
  expect_identical(y$string, "NC_045512.2:100-600")
  frames <- navFramesOfType(page, "getGenomicRegion")
  expect_identical(lapply(frames, function(f) f$message$requestId), list(1L, 2L))
  # a malformed reply gives the retry hint, not an error
  page$before <- list()
  page$region <- NULL
  expect_identical(getGenomicRegion(obj),
                   "genomic region not available, please try again in a few moments")
  # only replies to other requests: bounded by the timeout
  old <- options(igvR.timeout = 1)
  on.exit(options(old), add = TRUE)
  page$answer <- FALSE
  page$before <- list(list(name = "currentGenomicRegionReply.%s",
                           value = list(requestId = 99L, region = "x:1-2")))
  t0 <- Sys.time()
  expect_error(getGenomicRegion(obj), "timed out")
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 5)
})

test_that("widget path: getGenomicRegion returns the retry hint for a non-locus reply", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)
  page$region <- ""
  expect_identical(getGenomicRegion(obj),
                   "genomic region not available, please try again in a few moments")
})

test_that("widget path: a lost getGenomicRegion reply times out instead of hanging", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)  # connects but never answers
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  old <- options(igvR.timeout = 1)
  on.exit(options(old), add = TRUE)
  t0 <- Sys.time()
  expect_error(getGenomicRegion(obj), "timed out")
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  expect_true(elapsed >= 0.9 && elapsed < 5,
              info = sprintf("elapsed %.2fs", elapsed))
})

#----------------------------------------------------------------------------------------------------
# 3. removeTracksByName sends the SAME message igvShiny's ANY method sends
# (m2-ref/igvShiny/R/igvShiny.R:574-581): type "removeTracksByName",
# list(trackNames = ..., elementID = id). A single name stays a scalar on
# the wire (auto_unbox), a vector stays an array -- exactly what
# session$sendCustomMessage produces in a Shiny app.
test_that("widget path: removeTracksByName sends igvShiny's message verbatim", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)

  expect_identical(withVisible(removeTracksByName(obj, "GENES")),
                   list(value = "", visible = FALSE))
  ok <- navPumpUntil(function() length(navFramesOfType(page, "removeTracksByName")) == 1L)
  expect_true(ok)
  frame <- navFramesOfType(page, "removeTracksByName")[[1]]
  expect_identical(frame$message$trackNames, "GENES")
  expect_identical(frame$message$elementID, "igvR")
  expect_identical(sort(names(frame$message)), c("elementID", "trackNames"))
  # the wire form of a single name is a JSON string, not an array
  expect_true(grepl('"trackNames":"GENES"', page$raw[1], fixed = TRUE))

  removeTracksByName(obj, c("GENES", "other"))
  ok <- navPumpUntil(function() length(navFramesOfType(page, "removeTracksByName")) == 2L)
  expect_true(ok)
  frame <- navFramesOfType(page, "removeTracksByName")[[2]]
  expect_identical(frame$message$trackNames, c("GENES", "other"))
  expect_length(navFramesOfType(page, "igvR"), 0L)
})

#----------------------------------------------------------------------------------------------------
# 4. getSupportedGenomes answers offline on the widget path: no browser
# round-trip, no network. httr::HEAD is mocked to fail like an offline
# host, so the test also proves no fetch is attempted on this path.
test_that("widget path: getSupportedGenomes answers offline, no round-trip", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)
  local_mocked_bindings(HEAD = function(url, ...) stop("offline"), .package = "httr")
  genomes <- getSupportedGenomes(obj)
  expect_identical(genomes, currently.supported.stock.genomes(test = TRUE))
  expect_identical(genomes, igvShiny::get_basic_genomes())
  expect_length(page$frames, 0L)
})

test_that("genome lists agree: igvR built-in offerings vs igvShiny get_basic_genomes", {
  # plan open question 6: compare, do not merge (stage 3)
  expect_identical(currently.supported.stock.genomes(test = TRUE),
                   igvShiny::get_basic_genomes())
})

#----------------------------------------------------------------------------------------------------
# 5. setGenome / setCustomGenome re-render the widget: a NEW transport is
# started for the spec from igvShiny::parseAndValidateGenomeSpec(), opened
# in the viewer, and the old one closed once the new page reports igvReady.
# The igvR object is kept. Browser-free: the websocket client plays the
# new page and posts igvReady.
test_that("widget path: setCustomGenome re-renders with the SARS spec and waits for igvReady", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  oldUrl <- old$url
  oldSite <- old$site
  oldTracks <- old$tracksDir
  go <- sarsNavOptions()

  result <- NULL
  err <- NULL
  # setCustomGenome blocks waiting for igvReady; release it from a later
  # callback once the new transport's page (client) is connected
  releaseReady <- function() {
    tr <- igvR:::.widgetTransport(obj)
    if (identical(tr, old) || isTRUE(tr$closed)) {
      later::later(releaseReady, 0.05)
      return()
    }
    client <- tryCatch(navClient(tr), error = function(e) NULL)
    if (is.null(client)) {
      later::later(releaseReady, 0.05)
      return()
    }
    client$send(as.character(jsonlite::toJSON(
        list(name = "igvReady", value = "igvR"), auto_unbox = TRUE)))
    later::later(function() try(client$close(), silent = TRUE), 1)
  }
  later::later(releaseReady, 0.05)
  args <- list(obj = obj, id = "sars", genomeName = "SARS-CoV-2",
               fastaURL = go$fasta, fastaIndexURL = go$fastaIndex,
               geneAnnotationURL = go$annotation,
               initialLocus = "NC_045512.2:1-2000")
  result <- tryCatch(do.call(setCustomGenome, args),
                     error = function(e) {
                       err <<- conditionMessage(e)
                       NULL
                     })
  expect_null(err)
  tr <- igvR:::.widgetTransport(obj)
  expect_false(identical(tr, old))
  expect_true(isTRUE(old$closed))
  expect_false(dir.exists(oldSite))
  expect_false(dir.exists(oldTracks))
  expect_identical(navCurlStatus(oldUrl), "000")
  # the viewer opened the new page; the object's transport points at it
  expect_identical(w$seen$urls[length(w$seen$urls)], tr$url)
  expect_identical(igvR:::.widgetTransport(obj), tr)
  # the new page serves the SARS files from the NEW object's tracks dir
  expect_identical(navCurlStatus(paste0(tr$url, "tracks/", basename(go$fasta))), "200")
  expect_true(file.exists(file.path(tr$tracksDir, basename(go$fasta))))
  # the page spec carries the rewritten tracks/<file> URLs
  page <- navCurlBody(tr$url)
  expect_true(grepl(file.path("tracks", basename(go$fasta)), page, fixed = TRUE))
  # navigation works against the new transport
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page2 <- navPage(client)
  page2$region <- "NC_045512.2:100-600"
  x <- getGenomicRegion(obj)
  expect_identical(x$string, "NC_045512.2:100-600")
})

test_that("widget path: setGenome re-renders with a stock spec and waits for igvReady", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  releaseReady <- function() {
    tr <- igvR:::.widgetTransport(obj)
    if (identical(tr, old) || isTRUE(tr$closed)) {
      later::later(releaseReady, 0.05)
      return()
    }
    client <- tryCatch(navClient(tr), error = function(e) NULL)
    if (is.null(client)) {
      later::later(releaseReady, 0.05)
      return()
    }
    client$send(as.character(jsonlite::toJSON(
        list(name = "igvReady", value = "igvR"), auto_unbox = TRUE)))
    later::later(function() try(client$close(), silent = TRUE), 1)
  }
  later::later(releaseReady, 0.05)
  expect_no_error(setGenome(obj, "hg19"))
  tr <- igvR:::.widgetTransport(obj)
  expect_false(identical(tr, old))
  expect_true(isTRUE(old$closed))
  expect_identical(w$seen$urls[length(w$seen$urls)], tr$url)
  # the new page's widget spec asks for hg19
  page <- navCurlBody(tr$url)
  expect_true(grepl('"genomeName":"hg19"', page, fixed = TRUE))
  # unsupported genomes still error before any re-render
  expect_error(setGenome(obj, "noSuchGenome"))
  # "custom" is in the supported list but has no stock spec
  expect_error(setGenome(obj, "custom"), "setCustomGenome")
  expect_identical(igvR:::.widgetTransport(obj), tr)
})

test_that("widget path: a failed re-render keeps the old transport live", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  oldUrl <- old$url
  go <- sarsNavOptions()
  old2 <- options(igvR.timeout = 1)
  on.exit(options(old2), add = TRUE)
  # no page ever connects to the new transport: igvReady never arrives
  expect_error(setCustomGenome(obj, id = "sars", genomeName = "SARS-CoV-2",
                               fastaURL = go$fasta, fastaIndexURL = go$fastaIndex,
                               geneAnnotationURL = go$annotation),
               "timed out")
  expect_identical(igvR:::.widgetTransport(obj), old)
  expect_false(isTRUE(old$closed))
  expect_identical(navCurlStatus(oldUrl), "200")
})

test_that("widget path: an interrupted re-render rolls back to the old transport", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  started <- new.env()
  # Esc / Ctrl-C during the igvReady wait: an interrupt, not an error
  local_mocked_bindings(.waitForInput = function(tr, name, ...) {
    started$tr <- tr
    stop(structure(class = c("interrupt", "condition"), list(message = "")))
  })
  go <- sarsNavOptions()
  got <- tryCatch(setCustomGenome(obj, id = "sars", genomeName = "SARS-CoV-2",
                                  fastaURL = go$fasta, fastaIndexURL = go$fastaIndex,
                                  geneAnnotationURL = go$annotation),
                  interrupt = function(e) "interrupted")
  expect_identical(got, "interrupted")
  expect_identical(igvR:::.widgetTransport(obj), old)
  expect_false(isTRUE(old$closed))
  expect_true(isTRUE(started$tr$closed))
})

test_that("widget path: setCustomGenome rejects arguments igvShiny's spec cannot carry", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  go <- sarsNavOptions()
  base <- list(obj = obj, id = "sars", genomeName = "SARS-CoV-2",
               fastaURL = go$fasta, fastaIndexURL = go$fastaIndex)
  expect_error(do.call(setCustomGenome, c(base, list(cytobandURL = "https://x/cyto.txt"))),
               "not supported on the widget transport")
  expect_error(do.call(setCustomGenome, c(base, list(geneAnnotationTrackHeight = 300))),
               "geneAnnotationTrackHeight")
  expect_error(do.call(setCustomGenome, c(base, list(visibilityWindow = 500))),
               "visibilityWindow")
  # mixed local/remote sources are rejected too
  mixed <- base
  mixed$fastaIndexURL <- "https://x/i.fai"
  expect_error(do.call(setCustomGenome, mixed),
               "both be URLs or both be local files")
  # nothing was re-rendered
  expect_length(w$seen$urls, 1L)
  # integer defaults are the defaults, not unsupported values: the
  # call gets past the argument check and fails only on the timeout
  old2 <- options(igvR.timeout = 1)
  on.exit(options(old2), add = TRUE)
  expect_error(do.call(setCustomGenome,
                       c(base, list(geneAnnotationTrackHeight = 200L,
                                    visibilityWindow = 1000000L))),
               "timed out")
})

#----------------------------------------------------------------------------------------------------
# M2 stage 5: zoomIn, zoomOut, showTrackLabels and setTrackHeight send
# igvShiny's own messages (its ANY methods on the transport session);
# getTrackNames and saveToSVG wait for the requestId reply.
test_that("widget path: stage 5 commands send igvShiny's messages", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)

  quiet <- list(value = "", visible = FALSE)
  expect_identical(withVisible(zoomIn(obj)), quiet)
  expect_identical(withVisible(zoomOut(obj)), quiet)
  expect_identical(withVisible(showTrackLabels(obj, FALSE)), quiet)
  expect_identical(withVisible(setTrackHeight(obj, "a", 120)), quiet)
  ok <- navPumpUntil(function() length(page$frames) == 4L)
  expect_true(ok)
  expect_identical(vapply(page$frames, function(f) f$type, ""),
                   c("zoomIn", "zoomOut", "showTrackLabels", "setTrackHeight"))
  expect_identical(page$frames[[1]]$message, list(elementID = "igvR"))
  expect_identical(page$frames[[3]]$message, list(elementID = "igvR", newState = FALSE))
  expect_identical(page$frames[[4]]$message,
                   list(elementID = "igvR", trackName = "a", newHeight = 120L))
  # igvShiny's validation applies: a non-positive height is refused unsent
  expect_error(setTrackHeight(obj, "a", 0))
  expect_length(page$frames, 4L)
})

test_that("widget path: getTrackNames and saveToSVG return the page's reply", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)

  expect_identical(getTrackNames(obj), c("sars genes", "a"))
  page$trackNames <- character(0)
  expect_identical(getTrackNames(obj), character(0))
  svg <- tempfile(fileext = ".svg")
  on.exit(unlink(svg), add = TRUE)
  expect_identical(saveToSVG(obj, svg), sprintf("11 characters written to %s", svg))
  expect_identical(readLines(svg), "<svg></svg>")
  frames <- page$frames
  expect_identical(vapply(frames, function(f) f$type, ""),
                   c("getTrackNames", "getTrackNames", "saveToSVG"))
  expect_identical(lapply(frames, function(f) f$message$requestId), list(1L, 2L, 3L))
  # a render failure (svg null) is an error, and no file is written
  page$svg <- NULL
  unlink(svg)
  expect_error(saveToSVG(obj, svg), "could not render")
  expect_false(file.exists(svg))
  # nothing is left behind in the inputs
  expect_length(grep("#", ls(tr$inputs), value = TRUE, fixed = TRUE), 0L)
})

# review P1 (igvShiny #210 r1): a reply to another request on the same input,
# arriving in the same service() call as this request's reply, must not
# overwrite it (one slot per input name used to time this call out)
test_that("widget path: a second reply on the same input does not overwrite this one", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- navClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)
  old <- options(igvR.timeout = 2)
  on.exit(options(old), add = TRUE)
  page$after <- list(
      list(name = "trackNamesReply.%s",
           value = list(requestId = 99L, trackNames = "stale")),
      list(name = "currentGenomicRegionReply.%s",
           value = list(requestId = 98L, region = "x:1-2")))
  expect_identical(getTrackNames(obj), c("sars genes", "a"))
  expect_identical(getGenomicRegion(obj)$string, "NC_045512.2:1-2000")
  # nothing unsolicited or late is kept
  expect_length(grep("#", ls(tr$inputs), value = TRUE, fixed = TRUE), 0L)
  # a reply injected for the NEXT request id before it is sent is dropped
  # sync: the receiver handles frames of one socket in order, so once a
  # marker sent after them is stored, the frames before it were handled
  sync <- new.env(parent = emptyenv())
  sync$n <- 0L
  sendThenSync <- function(frames) {
    sync$n <- sync$n + 1L
    marker <- paste0("marker", sync$n)
    for (f in frames) client$send(f)
    client$send(sprintf('{"name":"%s","value":true}', marker))
    expect_true(navPumpUntil(function() exists(marker, envir = tr$inputs)))
  }
  nextId <- obj@widgetTransport$requestId + 1L
  sendThenSync(sprintf(paste0('{"name":"trackNamesReply.igvR",',
                              '"value":{"requestId":%d,"trackNames":["injected"]}}'), nextId))
  expect_length(grep("#", ls(tr$inputs), value = TRUE, fixed = TRUE), 0L)
  expect_identical(getTrackNames(obj), c("sars genes", "a"))
  # the receiver keeps two expected replies of one input apart, and drops
  # one nobody expects
  assign("trackNamesReply.igvR#7", TRUE, envir = tr$expected)
  assign("trackNamesReply.igvR#8", TRUE, envir = tr$expected)
  sendThenSync(c(
      '{"name":"trackNamesReply.igvR","value":{"requestId":7,"trackNames":["x"]}}',
      '{"name":"trackNamesReply.igvR","value":{"requestId":8,"trackNames":["y"]}}',
      '{"name":"trackNamesReply.igvR","value":{"requestId":9,"trackNames":["z"]}}'))
  expect_identical(get("trackNamesReply.igvR#7", envir = tr$inputs)$trackNames, "x")
  expect_identical(get("trackNamesReply.igvR#8", envir = tr$inputs)$trackNames, "y")
  expect_false(exists("trackNamesReply.igvR#9", envir = tr$inputs))
  # malformed ids on a reply input are dropped, not stored under the bare name
  sendThenSync(c(
      '{"name":"trackNamesReply.igvR","value":{"requestIdentifier":7,"trackNames":["p"]}}',
      '{"name":"trackNamesReply.igvR","value":{"requestId":"8","trackNames":["s"]}}',
      '{"name":"trackNamesReply.igvR","value":{"requestId":7.5,"trackNames":["f"]}}',
      '{"name":"trackNamesReply.igvR","value":{"requestId":[7],"trackNames":["a"]}}'))
  expect_false(exists("trackNamesReply.igvR", envir = tr$inputs))
  expect_identical(get("trackNamesReply.igvR#7", envir = tr$inputs)$trackNames, "x")
  expect_identical(get("trackNamesReply.igvR#8", envir = tr$inputs)$trackNames, "y")
})

# review P1 (#63 r1): a request started while another waits (e.g. from a
# callback run by httpuv::service()) must not remove the outer reply
test_that("a nested request leaves the outer request's reply alone", {
  inputs <- new.env(parent = emptyenv())
  expected <- new.env(parent = emptyenv())
  obj <- methods::new("igvR")
  obj@widgetTransport <- new.env(parent = emptyenv())
  receive <- function(name, value) {
    key <- igvR:::.transportInputName(name, value, expected)
    if (!is.null(key)) assign(key, value, envir = inputs)
  }
  tr <- list(id = "igvR", inputs = inputs, expected = expected,
             session = list(sendCustomMessage = function(type, message) {
               receive("trackNamesReply.igvR",
                       list(requestId = message$requestId,
                            trackNames = paste0("reply", message$requestId)))
               if (message$requestId == 1L)
                 expect_identical(
                     igvR:::.igvShinyRequest(obj, "getTrackNames",
                                             "trackNamesReply")$trackNames,
                     "reply2")
             }))
  local_mocked_bindings(.widgetTransportRequired = function(obj) tr)
  old <- options(igvR.timeout = 1)
  on.exit(options(old), add = TRUE)
  x <- igvR:::.igvShinyRequest(obj, "getTrackNames", "trackNamesReply")
  expect_identical(x$trackNames, "reply1")
  expect_length(ls(inputs), 0L)
  expect_length(ls(expected), 0L)
})

#----------------------------------------------------------------------------------------------------
# IGVS-57: setGenome must reuse the connected tab instead of opening a
# new one. A page on the old transport is told to navigate to the new
# URL over the existing websocket; a new tab (viewer / browseURL) opens
# only when no page is connected. Rollback sends the tab back to the old
# URL. Same harness: websocket client = page, recording viewer, and a
# mocked utils::browseURL for the no-viewer path.

# browseURL call recorder (mocked binding): counts calls, opens nothing
navBrowseRecorder <- function() {
  env <- new.env(parent = emptyenv())
  env$urls <- character(0)
  list(env = env, fn = function(url, ...) {
    env$urls <- c(env$urls, url)
    invisible(TRUE)
  })
}

# run setGenome(obj, "hg19") with a page (websocket client) connected to
# the OLD transport; the client plays the tab: on a "navigate" frame it
# records the URL and, when answerReady, reconnects to that transport
# and posts igvReady (as the reloaded page would)
navGenomeWithPage <- function(obj, answerReady = TRUE, timeout = 3) {
  old <- igvR:::.widgetTransport(obj)
  client <- navClient(old)
  page <- navPage(client)
  newClient <- NULL
  tab <- new.env(parent = emptyenv())
  tab$urls <- character(0)
  client$onMessage(function(event) {
    frame <- jsonlite::fromJSON(event$data)
    if (!identical(frame$type, "navigate"))
      return()
    tab$urls <- c(tab$urls, frame$message$url)
    if (!answerReady)
      return()
    tr <- igvR:::.widgetTransport(obj)
    if (isTRUE(tr$closed) || !identical(frame$message$url, tr$url))
      return()
    later::later(function() {
      newClient <<- tryCatch(navClient(tr), error = function(e) NULL)
      if (is.null(newClient))
        return()
      newClient$send(as.character(jsonlite::toJSON(
          list(name = "igvReady", value = "igvR"), auto_unbox = TRUE)))
    }, 0.05)
  })
  opts <- options(igvR.timeout = timeout)
  err <- tryCatch({
    setGenome(obj, "hg19")
    NULL
  }, error = function(e) conditionMessage(e))
  options(opts)
  list(old = old, page = page, tab = tab, err = err,
       cleanup = function() {
         try(client$close(), silent = TRUE)
         if (!is.null(newClient)) try(newClient$close(), silent = TRUE)
       })
}

test_that("IGVS-57: a connected page navigates in place; browseURL unused", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  oldUrl <- igvR:::.widgetTransport(obj)$url
  b <- navBrowseRecorder()
  local_mocked_bindings(browseURL = b$fn, .package = "utils")
  r <- navGenomeWithPage(obj)
  on.exit(r$cleanup(), add = TRUE)
  expect_null(r$err)
  tr <- igvR:::.widgetTransport(obj)
  # the connected page got exactly one navigate frame, to the new URL
  frames <- navFramesOfType(r$page, "navigate")
  expect_length(frames, 1L)
  expect_identical(frames[[1]]$message$url, tr$url)
  expect_identical(r$tab$urls, tr$url)
  # no second tab: neither the recording viewer nor browseURL ran again
  expect_identical(w$seen$urls, oldUrl)
  expect_length(b$env$urls, 0L)
  expect_true(isTRUE(r$old$closed))
})

test_that("IGVS-57: no connected page -> browseURL opens the new tab once", {
  skip_if_not_installed("websocket")
  b <- navBrowseRecorder()
  local_mocked_bindings(browseURL = b$fn, .package = "utils")
  # no viewer option: .startTransport falls back to utils::browseURL
  opts <- options(viewer = NULL)
  obj <- igvR(title = "hermes IGVS-57 no page")
  on.exit({
    try(closeWebSocket(obj), silent = TRUE)
    options(opts)
  })
  old <- igvR:::.widgetTransport(obj)
  oldUrl <- old$url
  releaseReady <- function() {
    tr <- igvR:::.widgetTransport(obj)
    if (identical(tr, old) || isTRUE(tr$closed)) {
      later::later(releaseReady, 0.05)
      return()
    }
    client <- tryCatch(navClient(tr), error = function(e) NULL)
    if (is.null(client)) {
      later::later(releaseReady, 0.05)
      return()
    }
    client$send(as.character(jsonlite::toJSON(
        list(name = "igvReady", value = "igvR"), auto_unbox = TRUE)))
    later::later(function() try(client$close(), silent = TRUE), 1)
  }
  later::later(releaseReady, 0.05)
  expect_no_error(setGenome(obj, "hg19"))
  tr <- igvR:::.widgetTransport(obj)
  expect_false(identical(tr, old))
  expect_true(isTRUE(old$closed))
  # exactly one NEW tab, opened by browseURL with the new URL (the
  # initial igvR() also opened one, with the old URL)
  expect_identical(b$env$urls, c(oldUrl, tr$url))
})

test_that("IGVS-57: igvReady never arrives -> tab returns to the old URL", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  b <- navBrowseRecorder()
  local_mocked_bindings(browseURL = b$fn, .package = "utils")
  r <- navGenomeWithPage(obj, answerReady = FALSE, timeout = 1)
  on.exit(r$cleanup(), add = TRUE)
  expect_match(r$err, "timed out")
  # rollback: the old transport is still the active one, live
  expect_identical(igvR:::.widgetTransport(obj), r$old)
  expect_false(isTRUE(r$old$closed))
  expect_identical(navCurlStatus(r$old$url), "200")
  # the tab went to the new URL and was sent BACK to the old one
  expect_length(r$tab$urls, 2L)
  expect_identical(r$tab$urls[2], r$old$url)
  expect_false(identical(r$tab$urls[1], r$old$url))
  expect_length(b$env$urls, 0L)
})

test_that("IGVS-57: an interrupted wait sends the connected tab back", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  client <- navClient(old)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- navPage(client)
  # Esc / Ctrl-C during the igvReady wait: an interrupt, not an error
  local_mocked_bindings(.waitForInput = function(tr, name, ...) {
    stop(structure(class = c("interrupt", "condition"), list(message = "")))
  })
  got <- tryCatch(setGenome(obj, "hg19"),
                  interrupt = function(e) "interrupted")
  expect_identical(got, "interrupted")
  expect_identical(igvR:::.widgetTransport(obj), old)
  expect_false(isTRUE(old$closed))
  # the tab had not moved yet: both navigate frames arrive on the OLD
  # socket -- out to the new URL, then back to the old one
  ok <- navPumpUntil(
      function() length(navFramesOfType(page, "navigate")) >= 2L)
  expect_true(ok)
  frames <- navFramesOfType(page, "navigate")
  expect_identical(frames[[2]]$message$url, old$url)
  expect_false(identical(frames[[1]]$message$url, old$url))
})

# A real browser closes the old socket as soon as location.replace() runs.
# These two cases play that: the tab leaves the old page, then either
# reaches the new transport (but never reports igvReady) or never arrives.
navLeavingTab <- function(obj, reachNew) {
  old <- igvR:::.widgetTransport(obj)
  client <- navClient(old)
  st <- new.env(parent = emptyenv())
  st$back <- character(0)
  st$new <- NULL
  client$onMessage(function(event) {
    frame <- jsonlite::fromJSON(event$data)
    tr <- igvR:::.widgetTransport(obj)
    if (!identical(frame$type, "navigate") ||
        !identical(frame$message$url, tr$url))
      return()
    later::later(function() {
      try(client$close(), silent = TRUE)
      if (!reachNew)
        return()
      st$new <- tryCatch(navClient(tr), error = function(e) NULL)
      if (is.null(st$new))
        return()
      st$new$onMessage(function(ev) {
        f <- jsonlite::fromJSON(ev$data)
        if (identical(f$type, "navigate"))
          st$back <- c(st$back, f$message$url)
      })
    }, 0.05)
  })
  opts <- options(igvR.timeout = 1)
  err <- tryCatch({
    setGenome(obj, "hg19")
    NULL
  }, error = function(e) conditionMessage(e))
  options(opts)
  list(old = old, st = st, err = err, cleanup = function() {
    try(client$close(), silent = TRUE)
    if (!is.null(st$new)) try(st$new$close(), silent = TRUE)
  })
}

test_that("IGVS-57: a moved tab that never gets ready is sent back", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  r <- navLeavingTab(w$obj, reachNew = TRUE)
  on.exit(r$cleanup(), add = TRUE)
  expect_match(r$err, "timed out")
  expect_identical(igvR:::.widgetTransport(w$obj), r$old)
  # the old socket is gone, so the way back is the NEW transport's socket
  navPumpUntil(function() length(r$st$back) >= 1L)
  expect_identical(r$st$back, r$old$url)
})

test_that("IGVS-57: a tab lost between pages gets the old URL reopened", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  r <- navLeavingTab(w$obj, reachNew = FALSE)
  on.exit(r$cleanup(), add = TRUE)
  expect_match(r$err, "timed out")
  expect_identical(igvR:::.widgetTransport(w$obj), r$old)
  # no socket on either side: the viewer opens the old URL again
  expect_identical(w$seen$urls, c(r$old$url, r$old$url))
})

test_that("IGVS-57: setGenome right after igvR() waits for the page", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  st <- new.env(parent = emptyenv())
  # the first page connects only 0.3 s after setGenome() starts
  later::later(function() {
    st$client <- navClient(old)
    st$client$onMessage(function(event) {
      frame <- jsonlite::fromJSON(event$data)
      if (!identical(frame$type, "navigate"))
        return()
      tr <- igvR:::.widgetTransport(obj)
      later::later(function() {
        st$new <- navClient(tr)
        st$new$send(as.character(jsonlite::toJSON(
            list(name = "igvReady", value = "igvR"), auto_unbox = TRUE)))
      }, 0.05)
    })
  }, 0.3)
  opts <- options(igvR.pageWait = 5, igvR.timeout = 5)
  on.exit({
    options(opts)
    if (!is.null(st$client)) try(st$client$close(), silent = TRUE)
    if (!is.null(st$new)) try(st$new$close(), silent = TRUE)
  }, add = TRUE)
  expect_no_error(setGenome(obj, "hg19"))
  # the late page was moved: the viewer opened nothing after igvR()
  expect_identical(w$seen$urls, old$url)
  expect_true(isTRUE(old$closed))
})

test_that("IGVS-57: a second interrupt during rollback still restores", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  client <- navClient(old)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  calls <- new.env(parent = emptyenv())
  calls$service <- 0L
  intr <- function(...) {
    stop(structure(class = c("interrupt", "condition"), list(message = "")))
  }
  # Esc during the wait, and again during the rollback's pump
  local_mocked_bindings(.waitForInput = intr)
  local_mocked_bindings(service = function(...) {
    calls$service <- calls$service + 1L
    intr()
  }, .package = "httpuv")
  got <- tryCatch(setGenome(obj, "hg19"),
                  interrupt = function(e) "interrupted")
  expect_identical(got, "interrupted")
  expect_gt(calls$service, 0L) # the pump ran and was interrupted
  expect_identical(igvR:::.widgetTransport(obj), old)
  expect_false(isTRUE(old$closed))
})

test_that("IGVS-57: an error from a callback during rollback still restores", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  client <- navClient(old)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  local_mocked_bindings(.waitForInput = function(...) stop("timed out"))
  local_mocked_bindings(service = function(...) stop("callback failed"),
                        .package = "httpuv")
  err <- tryCatch({
    setGenome(obj, "hg19")
    NULL
  }, error = function(e) conditionMessage(e))
  expect_identical(err, "timed out")
  expect_identical(igvR:::.widgetTransport(obj), old)
  expect_false(isTRUE(old$closed))
})

test_that("IGVS-57: rollback drops a forward frame the page never took", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  old <- igvR:::.widgetTransport(w$obj)
  # no page: a frame sent now waits in the outbox
  old$session$sendCustomMessage("navigate", list(url = "http://x/"))
  old$session$sendCustomMessage("other", list(a = 1))
  igvR:::.sendTabBack(old, old, wait = 0)
  typeOf <- function(f) {
    jsonlite::fromJSON(f, simplifyVector = FALSE)$type
  }
  types <- vapply(old$getOutbox(), typeOf, character(1))
  expect_identical(types, "other")
  # and the lost tab got the old URL reopened instead
  expect_identical(w$seen$urls, c(old$url, old$url))
})

test_that("IGVS-57: a page that never connects is waited for only once", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  old <- igvR:::.widgetTransport(w$obj)
  opts <- options(igvR.pageWait = 0.5)
  on.exit(options(opts), add = TRUE)
  t1 <- system.time(expect_false(igvR:::.pageConnected(old)))[["elapsed"]]
  t2 <- system.time(expect_false(igvR:::.pageConnected(old)))[["elapsed"]]
  expect_gte(t1, 0.4)
  expect_lt(t2, 0.2)
})

test_that("IGVS-57: rollback waits for a tab still on its way to the new page", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  obj <- w$obj
  old <- igvR:::.widgetTransport(obj)
  client <- navClient(old)
  st <- new.env(parent = emptyenv())
  st$back <- character(0)
  st$new <- NULL
  # the switch fails at once; rollback starts while the tab is still on
  # the old socket, which closes 0.15 s in; the new page connects at 0.6 s
  client$onMessage(function(event) {
    frame <- jsonlite::fromJSON(event$data)
    tr <- igvR:::.widgetTransport(obj)
    if (!identical(frame$type, "navigate") ||
        identical(frame$message$url, old$url))
      return()
    # still on the old socket when rollback starts, gone right after
    later::later(function() try(client$close(), silent = TRUE), 0.15)
    later::later(function() {
      st$new <- tryCatch(navClient(tr),
                         error = function(e) NULL)
      if (is.null(st$new))
        return()
      st$new$onMessage(function(ev) {
        f <- jsonlite::fromJSON(ev$data)
        if (identical(f$type, "navigate"))
          st$back <- c(st$back, f$message$url)
      })
    }, 0.6)
  })
  on.exit({
    try(client$close(), silent = TRUE)
    if (!is.null(st$new)) try(st$new$close(), silent = TRUE)
  }, add = TRUE)
  local_mocked_bindings(.waitForInput = function(tr, ...) {
    deadline <- Sys.time() + 0.1 # let the forward frame reach the tab
    while (Sys.time() < deadline) httpuv::service(20)
    stop("timed out")
  })
  err <- tryCatch({
    setGenome(obj, "hg19")
    NULL
  }, error = function(e) conditionMessage(e))
  expect_identical(err, "timed out")
  expect_identical(igvR:::.widgetTransport(obj), old)
  navPumpUntil(function() length(st$back) >= 1L)
  expect_identical(st$back, old$url)
  # the tab was found, so no extra viewer page
  expect_identical(w$seen$urls, old$url)
})

# A viewer that keeps its page in place (Positron): the page stays on the
# old socket and ignores "navigate". The recording viewer plays the IDE: a
# call with the new URL loads it, which then posts igvReady when ready.
navStayingPage <- function(obj, ready = TRUE) {
  old <- igvR:::.widgetTransport(obj)
  client <- navClient(old)
  page <- navPage(client)
  st <- new.env(parent = emptyenv())
  st$viewer <- character(0)
  st$new <- NULL
  opts <- options(igvR.navWait = 0.3, igvR.timeout = 2,
                  viewer = function(url, ...) {
    st$viewer <- c(st$viewer, url)
    tr <- igvR:::.widgetTransport(obj)
    if (!ready || !identical(url, tr$url))
      return(invisible(NULL))
    later::later(function() {
      st$new <- tryCatch(navClient(tr), error = function(e) NULL)
      if (!is.null(st$new))
        st$new$send(as.character(jsonlite::toJSON(
            list(name = "igvReady", value = "igvR"), auto_unbox = TRUE)))
    }, 0.05)
  })
  err <- tryCatch({
    setGenome(obj, "hg19")
    NULL
  }, error = function(e) conditionMessage(e))
  options(opts)
  list(old = old, page = page, st = st, err = err,
       cleanup = function() {
         try(client$close(), silent = TRUE)
         if (!is.null(st$new)) try(st$new$close(), silent = TRUE)
       })
}

test_that("IGVS-57: a page that ignores navigate gets the new URL via viewer", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  r <- navStayingPage(w$obj)
  on.exit(r$cleanup(), add = TRUE)
  expect_null(r$err)
  tr <- igvR:::.widgetTransport(w$obj)
  expect_false(identical(tr, r$old))
  expect_identical(r$st$viewer, tr$url)
  expect_length(navFramesOfType(r$page, "navigate"), 1L)
  expect_true(isTRUE(r$old$closed))
})

test_that("IGVS-57: a failed switch via viewer reopens the old URL there", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  r <- navStayingPage(w$obj, ready = FALSE)
  on.exit(r$cleanup(), add = TRUE)
  expect_match(r$err, "timed out")
  expect_identical(igvR:::.widgetTransport(w$obj), r$old)
  expect_false(isTRUE(r$old$closed))
  expect_length(r$st$viewer, 2L)
  expect_identical(r$st$viewer[2], r$old$url)
  # the page never left, so it gets no back frame
  navPumpUntil(function() FALSE, seconds = 0.3)
  expect_length(navFramesOfType(r$page, "navigate"), 1L)
})

test_that("IGVS-57: a page that leaves its socket is not reopened via viewer", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  old <- igvR:::.widgetTransport(w$obj)
  client <- navClient(old)
  client$onMessage(function(event) {
    if (identical(jsonlite::fromJSON(event$data)$type, "navigate"))
      client$close() # unload; the new page is slow and never gets ready
  })
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  opts <- options(igvR.navWait = 0.5, igvR.timeout = 1)
  on.exit(options(opts), add = TRUE)
  err <- tryCatch({
    setGenome(w$obj, "hg19")
    NULL
  }, error = function(e) conditionMessage(e))
  expect_match(err, "timed out")
  # no viewer call for the new URL; only the lost-tab reopen of the old one
  expect_identical(w$seen$urls, c(old$url, old$url))
})

test_that("IGVS-57: an interrupt inside the fallback viewer call reopens old", {
  skip_if_not_installed("websocket")
  w <- startNavIgvR()
  on.exit(closeNavIgvR(w))
  old <- igvR:::.widgetTransport(w$obj)
  client <- navClient(old)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  seen <- character(0)
  opts <- options(igvR.navWait = 0.3, viewer = function(url, ...) {
    seen <<- c(seen, url)
    if (!identical(url, old$url))
      stop(structure(class = c("interrupt", "condition"), list(message = "")))
  })
  on.exit(options(opts), add = TRUE)
  res <- tryCatch(setGenome(w$obj, "hg19"),
                  interrupt = function(e) "interrupted")
  expect_identical(res, "interrupted")
  expect_identical(igvR:::.widgetTransport(w$obj), old)
  # the viewer showed the new page, so it gets the old one back
  expect_length(seen, 2L)
  expect_identical(seen[2], old$url)
})
