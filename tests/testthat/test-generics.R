# M2 stage 3b/5: showGenomicRegion, getGenomicRegion, removeTracksByName,
# zoomIn, zoomOut, getTrackNames, setTrackHeight, showTrackLabels and
# saveToSVG are igvShiny's S4 generics with an igvR method, so attaching
# igvShiny after igvR no longer masks igvR's functions.
sharedGenerics <- c("showGenomicRegion", "getGenomicRegion", "removeTracksByName",
                    "zoomIn", "zoomOut", "getTrackNames", "setTrackHeight",
                    "showTrackLabels", "saveToSVG")

skip_if_not_installed("igvShiny")

test_that("igvR adds methods to igvShiny's generics, it defines none of its own", {
  for (f in sharedGenerics) {
    fdef <- getExportedValue("igvShiny", f)
    expect_identical(fdef@package, "igvShiny")
    expect_identical(getExportedValue("igvR", f)@package, "igvShiny")
    expect_false(is.null(methods::getMethod(fdef, "igvR", optional = TRUE)))
  }
})

test_that("either package's generic reaches the igvR method, positional or named", {
  obj <- methods::new("igvR")
  sent <- new.env(parent = emptyenv())
  sent$msgs <- list()
  with_mocked_bindings(
      send = function(obj, msg) {
        sent$msgs[[length(sent$msgs) + 1L]] <- msg
        invisible(NULL)
      },
      browserResponseReady = function(obj) TRUE,
      getBrowserResponse = function(obj) "chr5:88,717,241-88,884,466",
      .package = "igvR",
      code = {
        igvShiny::showGenomicRegion(obj, "chr1:10-60")
        igvR::showGenomicRegion(obj, region = "chr1:10-60")
        igvShiny::removeTracksByName(obj, c("a", "b"))
        igvR::removeTracksByName(obj, trackNames = c("a", "b"))
        x <- igvShiny::getGenomicRegion(obj)
        igvR::showGenomicRegion(obj, id = "chr1:10-60")
        y <- igvR::getGenomicRegion(obj)
      })
  expect_length(sent$msgs, 7L)
  expect_identical(sent$msgs[[1]], sent$msgs[[2]])
  expect_identical(sent$msgs[[1]], sent$msgs[[6]])
  expect_identical(x, y)
  expect_identical(sent$msgs[[1]]$payload, list(regionString = "chr1:10-60"))
  expect_identical(sent$msgs[[3]], sent$msgs[[4]])
  expect_identical(sent$msgs[[3]]$payload, c("a", "b"))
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

test_that("stage 5 generics reach the igvR method on the default transport", {
  obj <- methods::new("igvR")
  sent <- new.env(parent = emptyenv())
  sent$msgs <- list()
  svg <- tempfile(fileext = ".svg")
  on.exit(unlink(svg))
  with_mocked_bindings(
      send = function(obj, msg) {
        sent$msgs[[length(sent$msgs) + 1L]] <- msg
        invisible(NULL)
      },
      browserResponseReady = function(obj) TRUE,
      getBrowserResponse = function(obj) "<svg/>",
      .package = "igvR",
      code = {
        igvShiny::zoomIn(obj)
        zoomOut(obj)
        showTrackLabels(obj, FALSE)
        igvShiny::showTrackLabels(obj, newState = TRUE)
        setTrackHeight(obj, "GENES", 120)
        setTrackHeight(obj, "GENES", newHeight = 120)
        igvShiny::setTrackHeight(obj, trackName = "GENES", newHeight = 120)
        setTrackHeight(obj, 120, trackName = "GENES")
        setTrackHeight(obj, factor("GENES"), 120)
        getTrackNames(obj)
        res <- saveToSVG(obj, svg)
      })
  cmds <- vapply(sent$msgs, function(m) m$cmd, "")
  expect_identical(cmds, c("zoomIn", "zoomOut", "showTrackLabels", "showTrackLabels",
                           rep("setBrowserTrackHeight", 5L), "getTrackNames", "getSVG"))
  expect_identical(sent$msgs[[3]]$payload, list(newState = FALSE))
  expect_identical(sent$msgs[[4]]$payload, list(newState = TRUE))
  for (i in 5:8)
    expect_identical(sent$msgs[[i]]$payload, list(trackName = "GENES", newHeight = 120))
  expect_identical(sent$msgs[[9]]$payload, list(trackName = factor("GENES"), newHeight = 120))
  expect_identical(readLines(svg), "<svg/>")
  expect_identical(res, sprintf("6 characters written to %s", svg))

  # wrong argument shapes fail before anything is sent
  n <- length(sent$msgs)
  expect_error(zoomIn(obj, "igvShiny_0"), "without id")
  expect_error(getTrackNames(obj, requestId = 3), "without requestId")
  expect_error(showTrackLabels(obj), "newState once")
  expect_error(setTrackHeight(obj, "GENES"), "once each")
  expect_error(setTrackHeight(obj, "GENES", "OTHER", 120), "once each")
  expect_error(saveToSVG(obj), "file name")
  expect_length(sent$msgs, n)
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
