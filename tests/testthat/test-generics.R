# M2 stage 3b: showGenomicRegion, getGenomicRegion and removeTracksByName
# are igvShiny's S4 generics with an igvR method, so attaching igvShiny
# after igvR no longer masks igvR's functions.

skip_if_not_installed("igvShiny")

test_that("igvR adds methods to igvShiny's generics, it defines none of its own", {
  for (f in c("showGenomicRegion", "getGenomicRegion", "removeTracksByName")) {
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
      })
  expect_length(sent$msgs, 5L)
  expect_identical(sent$msgs[[1]], sent$msgs[[2]])
  expect_identical(sent$msgs[[1]]$payload, list(regionString = "chr1:10-60"))
  expect_identical(sent$msgs[[3]], sent$msgs[[4]])
  expect_identical(sent$msgs[[3]]$payload, c("a", "b"))
  expect_identical(x$chrom, "chr5")

  # the value must come exactly once
  expect_error(showGenomicRegion(obj), "region once")
  expect_error(showGenomicRegion(obj, "chr1:10-60", region = "chr2:1-9"), "region once")
  expect_error(removeTracksByName(obj), "trackNames once")
  expect_length(sent$msgs, 5L)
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

test_that("attach order of igvR and igvShiny does not matter", {
  skip_if(!nzchar(system.file(package = "igvR")), "igvR not installed")
  rscript <- file.path(R.home("bin"), "Rscript")
  probe <- function(first, second) {
    code <- sprintf(paste0(
        "suppressPackageStartupMessages({library(%s); library(%s)});",
        "ok <- vapply(c('showGenomicRegion', 'getGenomicRegion', 'removeTracksByName'),",
        " function(f) !is.null(methods::getMethod(get(f), 'igvR', optional = TRUE)),",
        " logical(1)); cat(all(ok))"), first, second)
    libs <- .libPaths() # nolint: undesirable_function_linter. read only
    out <- system2(rscript, c("--vanilla", "-e", shQuote(code)), stdout = TRUE,
                   env = paste0("R_LIBS=", paste(libs, collapse = .Platform$path.sep)))
    utils::tail(out, 1)
  }
  expect_identical(probe("igvR", "igvShiny"), "TRUE")
  expect_identical(probe("igvShiny", "igvR"), "TRUE")
})
