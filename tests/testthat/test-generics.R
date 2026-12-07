# M2 stage 3b/5/6b/7: showGenomicRegion, getGenomicRegion, removeTracksByName,
# zoomIn, zoomOut, getTrackNames, setTrackHeight, showTrackLabels, saveToSVG
# and setTrackClickFunction are igvShiny's S4 generics with an igvR method,
# so attaching igvShiny after igvR no longer masks igvR's functions.
sharedGenerics <- c("showGenomicRegion", "getGenomicRegion", "removeTracksByName",
                    "zoomIn", "zoomOut", "getTrackNames", "setTrackHeight",
                    "showTrackLabels", "saveToSVG", "setTrackClickFunction")

skip_if_not_installed("igvShiny")

test_that("igvR adds methods to igvShiny's generics, it defines none of its own", {
  for (f in sharedGenerics) {
    fdef <- getExportedValue("igvShiny", f)
    expect_identical(fdef@package, "igvShiny")
    expect_identical(getExportedValue("igvR", f)@package, "igvShiny")
    expect_false(is.null(methods::getMethod(fdef, "igvR", optional = TRUE)))
  }
})

# a bare igvR object whose widgetTransport slot holds a recording fake
# session: no server, no browser. `reply` is what .waitForInput returns
# for a waiting request; `sendCustomMessage` records every frame.
fakeTransportIgvR <- function() {
  sent <- new.env(parent = emptyenv())
  sent$msgs <- list()
  tr <- list(id = "igvR",
             inputs = new.env(parent = emptyenv()),
             expected = new.env(parent = emptyenv()),
             session = list(sendCustomMessage = function(type, message) {
               sent$msgs[[length(sent$msgs) + 1L]] <- list(type = type, message = message)
               invisible(NULL)
             }))
  env <- new.env(parent = emptyenv())
  env$transport <- tr
  obj <- methods::new("igvR", widgetTransport = env)
  list(obj = obj, sent = sent)
}

test_that("either package's generic reaches the igvR method, positional or named", {
  f <- fakeTransportIgvR()
  obj <- f$obj
  sent <- f$sent
  local_mocked_bindings(
      .waitForInput = function(tr, name, ...) list(region = "chr5:88,717,241-88,884,466"),
      .package = "igvR")
  igvShiny::showGenomicRegion(obj, "chr1:10-60")
  igvR::showGenomicRegion(obj, region = "chr1:10-60")
  igvShiny::removeTracksByName(obj, c("a", "b"))
  igvR::removeTracksByName(obj, trackNames = c("a", "b"))
  x <- igvShiny::getGenomicRegion(obj)
  igvR::showGenomicRegion(obj, id = "chr1:10-60")
  y <- igvR::getGenomicRegion(obj)
  # 3 showGenomicRegion + 2 removeTracksByName + 2 getGenomicRegion frames
  expect_length(sent$msgs, 7L)
  types <- vapply(sent$msgs, function(m) m$type, "")
  expect_identical(types, c(rep("showGenomicRegion", 2L), rep("removeTracksByName", 2L),
                            "getGenomicRegion", "showGenomicRegion", "getGenomicRegion"))
  expect_identical(sent$msgs[[1]], sent$msgs[[2]])
  expect_identical(sent$msgs[[1]], sent$msgs[[6]])
  expect_identical(x, y)
  expect_identical(sent$msgs[[1]]$message, list(region = "chr1:10-60", elementID = "igvR"))
  expect_identical(sent$msgs[[3]], sent$msgs[[4]])
  expect_identical(sent$msgs[[3]]$message$trackNames, c("a", "b"))
  expect_identical(x$chrom, "chr5")

  # the value must come exactly once
  expect_error(showGenomicRegion(obj), "region once")
  expect_error(showGenomicRegion(obj, "chr1:10-60", region = "chr2:1-9"), "region once")
  expect_error(removeTracksByName(obj), "trackNames once")
  expect_error(removeTracksByName(obj, "a", trackNames = "b"), "trackNames once")
  expect_error(igvR::getGenomicRegion(obj, id = "other"), "without id")
  expect_length(sent$msgs, 7L)
})

test_that("the igvShiny session method still answers through igvR's export", {
  sent <- new.env(parent = emptyenv())
  session <- list(sendCustomMessage = function(type, message) {
    sent$type <- type
    sent$message <- message
  })
  igvR::showGenomicRegion(session, "igvShiny_0", "MEF2C")
  expect_identical(sent$type, "showGenomicRegion")
  expect_identical(sent$message, list(region = "MEF2C", elementID = "igvShiny_0"))
})

test_that("stage 5 generics reach the igvR method and send igvShiny's messages", {
  f <- fakeTransportIgvR()
  obj <- f$obj
  sent <- f$sent
  svg <- tempfile(fileext = ".svg")
  on.exit(unlink(svg))
  local_mocked_bindings(
      .waitForInput = function(tr, name, ...) {
        if (grepl("^trackNamesReply", name))
          list(trackNames = c("GENES"))
        else
          list(svg = "<svg/>")
      },
      .package = "igvR")
  igvShiny::zoomIn(obj)
  zoomOut(obj)
  showTrackLabels(obj, FALSE)
  igvShiny::showTrackLabels(obj, newState = TRUE)
  setTrackHeight(obj, "GENES", 120)
  setTrackHeight(obj, "GENES", newHeight = 120)
  igvShiny::setTrackHeight(obj, trackName = "GENES", newHeight = 120)
  setTrackHeight(obj, 120, trackName = "GENES")
  expect_identical(getTrackNames(obj), "GENES")
  res <- saveToSVG(obj, svg)
  types <- vapply(sent$msgs, function(m) m$type, "")
  expect_identical(types, c("zoomIn", "zoomOut", "showTrackLabels", "showTrackLabels",
                            rep("setTrackHeight", 4L), "getTrackNames", "saveToSVG"))
  expect_identical(sent$msgs[[3]]$message, list(elementID = "igvR", newState = FALSE))
  expect_identical(sent$msgs[[4]]$message, list(elementID = "igvR", newState = TRUE))
  for (i in 5:8)
    expect_identical(sent$msgs[[i]]$message[c("trackName", "newHeight")],
                     list(trackName = "GENES", newHeight = 120))
  expect_identical(readLines(svg), "<svg/>")
  expect_identical(res, sprintf("6 characters written to %s", svg))

  # wrong argument shapes fail before anything is sent
  n <- length(sent$msgs)
  # igvShiny's sender validates the name: a factor is refused unsent
  expect_error(setTrackHeight(obj, factor("GENES"), 120), "trackName")
  expect_error(zoomIn(obj, "igvShiny_0"), "without id")
  expect_error(getTrackNames(obj, requestId = 3), "without requestId")
  expect_error(showTrackLabels(obj), "newState once")
  expect_error(setTrackHeight(obj, "GENES"), "once each")
  expect_error(setTrackHeight(obj, "GENES", "OTHER", 120), "once each")
  expect_error(saveToSVG(obj), "file name")
  expect_length(sent$msgs, n)
})

test_that("setBrowserWindowTitle and closeWebSocket are igvR's own generics", {
  for (f in c("setBrowserWindowTitle", "closeWebSocket")) {
    fdef <- getExportedValue("igvR", f)
    expect_true(methods::isGeneric(f, where = asNamespace("igvR")))
    expect_identical(fdef@package, "igvR")
    expect_false(is.null(methods::getMethod(fdef, "igvR", optional = TRUE)))
  }
})

test_that("attach order of igvR and igvShiny does not matter", {
  # the child process loads igvR from the library, so the probe only means
  # something when this process runs that same installed igvR (R CMD check),
  # not a source checkout loaded by pkgload
  # (lib.loc given: without it find.package() returns the loaded namespace)
  libs <- .libPaths() # nolint: undesirable_function_linter. read only
  installed <- find.package("igvR", lib.loc = libs, quiet = TRUE)
  skip_if(length(installed) == 0L, "igvR not installed")
  skip_if(!identical(normalizePath(installed),
                     normalizePath(getNamespaceInfo("igvR", "path"))),
          "igvR under test is not the installed copy")
  rscript <- file.path(R.home("bin"), "Rscript")
  # R_LIBS through the environment, not system2(env =): on Windows env is
  # pasted after the executable and becomes the script name
  old <- Sys.getenv("R_LIBS", unset = NA)
  Sys.setenv(R_LIBS = paste(libs, collapse = .Platform$path.sep))
  on.exit(if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old))
  probe <- function(first, second) {
    code <- sprintf(paste0(
        "suppressPackageStartupMessages({library(%s); library(%s)});",
        "ok <- vapply(c(", toString(sprintf("'%s'", sharedGenerics)), "),",
        " function(f) !is.null(methods::getMethod(get(f), 'igvR', optional = TRUE)),",
        " logical(1));",
        "cat(normalizePath(getNamespaceInfo('igvR', 'path')),",
        " normalizePath(getNamespaceInfo('igvShiny', 'path')), all(ok), sep = '\\n')"),
        first, second)
    out <- suppressWarnings(
        system2(rscript, c("--vanilla", "-e", shQuote(code)), stdout = TRUE, stderr = TRUE))
    expect_null(attr(out, "status"))
    utils::tail(out, 3L)
  }
  expected <- c(normalizePath(getNamespaceInfo("igvR", "path")),
                normalizePath(getNamespaceInfo("igvShiny", "path")), "TRUE")
  expect_identical(probe("igvR", "igvShiny"), expected)
  expect_identical(probe("igvShiny", "igvR"), expected)
})
