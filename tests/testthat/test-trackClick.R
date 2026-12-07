# M2 stage 6b: setTrackClickFunction is an igvR method on igvShiny's generic;
# enableMotifLogoPopups installs a track-click function over the motif logo
# pngs displayTrack writes into the object's own tracks directory.
# Browser-free: a recording fake transport (as in test-generics.R) stands in
# for the page; the JS behaviour runs in node when available.

skip_if_not_installed("igvShiny")

# a bare igvR object whose widgetTransport slot holds a recording fake
# session: no server, no browser. tracksDir is real so file-writing paths
# (motif logos) can be exercised.
clickFakeIgvR <- function() {
  sent <- new.env(parent = emptyenv())
  sent$msgs <- list()
  dir <- tempfile("clickFakeTracks")
  dir.create(dir)
  tr <- list(id = "igvR",
             tracksDir = dir,
             inputs = new.env(parent = emptyenv()),
             expected = new.env(parent = emptyenv()),
             session = list(sendCustomMessage = function(type, message) {
               sent$msgs[[length(sent$msgs) + 1L]] <- list(type = type, message = message)
               invisible(NULL)
             }))
  env <- new.env(parent = emptyenv())
  env$transport <- tr
  obj <- methods::new("igvR", widgetTransport = env)
  list(obj = obj, sent = sent, tr = tr)
}

test_that("setTrackClickFunction sends igvShiny's message, positional or named, list or NULL", {
  f <- clickFakeIgvR()
  obj <- f$obj
  sent <- f$sent
  fn <- list(arguments = "track, popoverData", body = "return 'clicked';")
  setTrackClickFunction(obj, fn)
  igvShiny::setTrackClickFunction(obj, javascriptFunction = fn)
  setTrackClickFunction(obj, NULL)
  setTrackClickFunction(obj, javascriptFunction = NULL)
  types <- vapply(sent$msgs, function(m) m$type, "")
  expect_identical(types, rep("setTrackClickFunction", 4L))
  for (i in 1:2)
    expect_identical(sent$msgs[[i]]$message,
                     list(elementID = "igvR", arguments = "track, popoverData",
                          body = "return 'clicked';"))
  # NULL reaches igvShiny: null arguments and body remove the function
  for (i in 3:4)
    expect_identical(sent$msgs[[i]]$message,
                     list(elementID = "igvR", arguments = NULL, body = NULL))
  # the value must come exactly once; id is never a viewer id
  expect_error(setTrackClickFunction(obj, fn, javascriptFunction = fn),
               "javascriptFunction once")
  expect_error(setTrackClickFunction(obj), "javascriptFunction once")
  # igvShiny's validation passes through (missing body)
  expect_error(setTrackClickFunction(obj, list(arguments = "a")), "javascriptFunction")
  expect_length(sent$msgs, 4L)
})

test_that(".writeMotifLogoImages writes served pngs, keeps unknown and other names", {
  skip_if_not_installed("seqLogo")
  dir <- tempfile("motifLogos")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  pwm <- matrix(rep(c(0.7, 0.1, 0.1, 0.1), 6), nrow = 4L,
                dimnames = list(c("A", "C", "G", "T"), NULL))
  lookup <- function(id) if (identical(id, "known-motif")) pwm else NULL
  tbl <- data.frame(chrom = rep("chr1", 3), start = c(100, 300, 500),
                    end = c(200, 400, 600),
                    name = c("MotifDb::known-motif", "MotifDb::no-such-motif", "plain"),
                    stringsAsFactors = FALSE)
  dev <- grDevices::dev.cur()
  out <- igvR:::.writeMotifLogoImages(tbl, dir, lookup = lookup)
  expect_identical(grDevices::dev.cur(), dev)
  expect_match(out$name[1], "^tracks/file.*\\.png$")
  png <- file.path(dir, basename(out$name[1]))
  expect_true(file.exists(png))
  signature <- readBin(png, "raw", n = 8L)
  expect_identical(signature, as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
  # unknown motif ids and non-MotifDb rows keep their names
  expect_identical(out$name[2], "MotifDb::no-such-motif")
  expect_identical(out$name[3], "plain")
  expect_identical(out[, c("chrom", "start", "end")], tbl[, c("chrom", "start", "end")])
  # the prefix match is case-insensitive and anchored
  tbl2 <- data.frame(name = c("motifdb::known-motif", "xMotifDb::known-motif"),
                     stringsAsFactors = FALSE)
  out2 <- igvR:::.writeMotifLogoImages(tbl2, dir, lookup = lookup)
  expect_match(out2$name[1], "^tracks/")
  expect_identical(out2$name[2], "xMotifDb::known-motif")
  # a throwing lookup errors without leaving a device open
  expect_error(igvR:::.writeMotifLogoImages(tbl, dir,
                                            lookup = function(id) stop("lookup failed")),
               "lookup failed")
  expect_identical(grDevices::dev.cur(), dev)
})

test_that(".writeMotifLogoImages draws a real MotifDb pwm", {
  skip_if_not_installed("MotifDb")
  skip_if_not_installed("seqLogo")
  dir <- tempfile("motifLogosReal")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  tbl <- data.frame(chrom = "chr5", start = 88883100, end = 88883150,
                    name = "MotifDb::Hsapiens-jaspar2018-MEF2C-MA0497.1",
                    stringsAsFactors = FALSE)
  out <- igvR:::.writeMotifLogoImages(tbl, dir)
  expect_match(out$name[1], "^tracks/file.*\\.png$")
  png <- file.path(dir, basename(out$name[1]))
  expect_true(file.exists(png))
  expect_gt(file.info(png)$size, 0)
})

test_that("enableMotifLogoPopups installs the logo function or removes it", {
  f <- clickFakeIgvR()
  obj <- f$obj
  sent <- f$sent
  expect_identical(withVisible(enableMotifLogoPopups(obj, TRUE)),
                   list(value = "", visible = FALSE))
  expect_length(sent$msgs, 1L)
  msg <- sent$msgs[[1]]
  expect_identical(msg$type, "setTrackClickFunction")
  expect_identical(msg$message$elementID, "igvR")
  expect_identical(msg$message$arguments, "track, popoverData")
  expect_match(msg$message$body, "tracks/", fixed = TRUE)
  expect_match(msg$message$body, ".png", fixed = TRUE)
  expect_false(grepl("http:", msg$message$body, fixed = TRUE))
  expect_false(grepl("console.log", msg$message$body, fixed = TRUE))
  enableMotifLogoPopups(obj, FALSE)
  expect_length(sent$msgs, 2L)
  expect_identical(sent$msgs[[2]]$message,
                   list(elementID = "igvR", arguments = NULL, body = NULL))
  expect_error(enableMotifLogoPopups(obj, "yes"), "status")
  expect_length(sent$msgs, 2L)
})

test_that("displayTrack serves a MotifDb-named element as a tracks/ png in the bed", {
  skip_if_not_installed("MotifDb")
  skip_if_not_installed("seqLogo")
  f <- clickFakeIgvR()
  obj <- f$obj
  sent <- f$sent
  tr <- f$tr
  tbl <- data.frame(chrom = rep("chr5", 2), start = c(88883100, 88883300),
                    end = c(88883150, 88883350),
                    name = c("MotifDb::Hsapiens-jaspar2018-MEF2C-MA0497.1", "fubar"),
                    stringsAsFactors = FALSE)
  track <- DataFrameAnnotationTrack("motifs", tbl)
  displayTrack(obj, track)
  loads <- Filter(function(m) identical(m$type, "loadBedTrackFromFile"), sent$msgs)
  expect_length(loads, 1L)
  bedPath <- loads[[1]]$message$bedFilepath
  expect_match(bedPath, "^tracks/")
  # the fake session does not relocate builder files: igvShiny wrote the bed
  # into its shared tracks root
  bedFile <- file.path(igvShiny::get_tracks_dir(), basename(bedPath))
  on.exit(unlink(bedFile), add = TRUE)
  bed <- read.table(bedFile, sep = "\t", stringsAsFactors = FALSE)
  expect_identical(NROW(bed), 2L)
  # the payload is sorted by start: the motif row (earlier start) comes first
  expect_match(bed$V4[1], "^tracks/file.*\\.png$")
  expect_identical(bed$V4[2], "fubar")
  png <- file.path(tr$tracksDir, basename(bed$V4[1]))
  expect_true(file.exists(png))
  expect_identical(readBin(png, "raw", n = 4L), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
})

test_that("the motif popup body behaves in JS: img for tracks png, undefined otherwise", {
  skip_if(!nzchar(Sys.which("node")), "node not on PATH")
  f <- clickFakeIgvR()
  enableMotifLogoPopups(f$obj, TRUE)
  body <- f$sent$msgs[[1]]$message$body
  dir <- tempfile("popupJs")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  bodyFile <- file.path(dir, "body.js")
  writeLines(body, bodyFile)
  harness <- file.path(dir, "harness.js")
  writeLines(c(
    "const fs = require('fs');",
    "const body = fs.readFileSync(process.argv[2], 'utf8');",
    "const fn = new Function('track, popoverData', body);",
    "const track = {name: 'motifs'};",
    "const a = fn(track, [{name: 'name', value: 'tracks/x.png'}]);",
    "const b = fn(track, [{name: 'name', value: 'plain'}]);",
    "const c = fn(track, []);",
    "if (a !== \"<img src='tracks/x.png' width='300'/>\") {",
    "  console.error('FAIL img: ' + a); process.exit(1);",
    "}",
    "if (b !== undefined || c !== undefined) {",
    "  console.error('FAIL undefined: ' + b + ', ' + c); process.exit(1);",
    "}",
    "console.log('POPUP TEST PASS');"),
    harness)
  out <- system2("node", c(shQuote(harness), shQuote(bodyFile)),
                 stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  expect_true(is.null(status) || identical(status, 0L),
              info = paste(out, collapse = "\n"))
  expect_true(any(grepl("^POPUP TEST PASS", out)),
              info = paste(out, collapse = "\n"))
})

test_that(".writeMotifLogoImages takes a factor name column", {
  skip_if_not_installed("seqLogo")
  dir <- tempfile("motifLogos")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  pwm <- matrix(rep(c(0.7, 0.1, 0.1, 0.1), 6), nrow = 4L,
                dimnames = list(c("A", "C", "G", "T"), NULL))
  tbl <- data.frame(name = c("MotifDb::known-motif", "plain"),
                    stringsAsFactors = TRUE)
  out <- expect_silent(igvR:::.writeMotifLogoImages(tbl, dir,
                                                    lookup = function(id) pwm))
  expect_match(out$name[1], "^tracks/file.*\\.png$")
  expect_identical(out$name[2], "plain")
})

test_that("the motif logo function matches igv.js's \"Name\" popover field", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "node not available")
  f <- clickFakeIgvR()
  enableMotifLogoPopups(f$obj, TRUE)
  body <- f$sent$msgs[[1]]$message$body
  js <- tempfile(fileext = ".js")
  on.exit(unlink(js), add = TRUE)
  # popoverData shaped as igv.js 3.8.4 emits it for a BED feature
  writeLines(c(
    sprintf("var fn = new Function('track', 'popoverData', %s);",
            jsonlite::toJSON(body, auto_unbox = TRUE)),
    "console.log(fn(null, [{name: 'Name', value: 'tracks/logo.png'}]));",
    "console.log(String(fn(null, [{name: 'Name', value: 'plain'}])));"), js)
  out <- system2(node, shQuote(js), stdout = TRUE)
  expect_identical(out, c("<img src='tracks/logo.png' width='300'/>", "undefined"))
})
