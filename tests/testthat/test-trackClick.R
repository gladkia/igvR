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
  tr <- list2env(list(id = "igvR",
             tracksDir = dir,
             inputs = new.env(parent = emptyenv()),
             expected = new.env(parent = emptyenv()),
             session = list(sendCustomMessage = function(type, message) {
               sent$msgs[[length(sent$msgs) + 1L]] <- list(type = type, message = message)
               invisible(NULL)
             })), parent = emptyenv())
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

test_that(".writeMotifLogoImages writes served pngs named by element, once per motif", {
  skip_if_not_installed("seqLogo")
  dir <- tempfile("motifLogos")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  pwm <- matrix(rep(c(0.7, 0.1, 0.1, 0.1), 6), nrow = 4L,
                dimnames = list(c("A", "C", "G", "T"), NULL))
  lookup <- function(id) if (identical(id, "known-motif")) pwm else NULL
  dev <- grDevices::dev.cur()
  # unknown motif ids and other names are left out; the prefix match is
  # case-insensitive and anchored
  out <- igvR:::.writeMotifLogoImages(
    c("MotifDb::known-motif", "MotifDb::no-such-motif", "plain",
      "MotifDb::known-motif", "motifdb::known-motif", "xMotifDb::known-motif"),
    dir, lookup = lookup)
  expect_identical(grDevices::dev.cur(), dev)
  expect_named(out, c("MotifDb::known-motif", "motifdb::known-motif"))
  expect_match(out, "^tracks/file.*\\.png$")
  expect_length(list.files(dir), 2L)
  expect_identical(readBin(file.path(dir, basename(out[[1]])), "raw", n = 8L),
                   as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
  expect_identical(igvR:::.writeMotifLogoImages("plain", dir, lookup = lookup), character())
  # a throwing lookup errors without leaving a device open
  expect_error(igvR:::.writeMotifLogoImages("MotifDb::x", dir,
                                            lookup = function(id) stop("lookup failed")),
               "lookup failed")
  expect_identical(grDevices::dev.cur(), dev)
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
  expect_match(msg$message$body, "var logos = {};", fixed = TRUE)
  expect_false(grepl("http:", msg$message$body, fixed = TRUE))
  expect_false(grepl("console.log", msg$message$body, fixed = TRUE))
  enableMotifLogoPopups(obj, FALSE)
  expect_length(sent$msgs, 2L)
  expect_identical(sent$msgs[[2]]$message,
                   list(elementID = "igvR", arguments = NULL, body = NULL))
  expect_error(enableMotifLogoPopups(obj, "yes"), "status")
  expect_length(sent$msgs, 2L)
})

test_that("displayTrack keeps MotifDb names as labels and draws their logos", {
  skip_if_not_installed("MotifDb")
  skip_if_not_installed("seqLogo")
  f <- clickFakeIgvR()
  obj <- f$obj
  sent <- f$sent
  tr <- f$tr
  motif <- "MotifDb::Hsapiens-jaspar2018-MEF2C-MA0497.1"
  tbl <- data.frame(chrom = rep("chr5", 2), start = c(88883100, 88883300),
                    end = c(88883150, 88883350),
                    stringsAsFactors = FALSE)
  tbl$name <- factor(c(motif, "fubar"))   # a factor column works too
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
  expect_identical(bed$V4, c(motif, "fubar"))
  expect_named(tr$motifLogos, motif)
  png <- file.path(tr$tracksDir, basename(tr$motifLogos[[motif]]))
  expect_identical(readBin(png, "raw", n = 4L), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  clicks <- function() Filter(function(m) identical(m$type, "setTrackClickFunction"), sent$msgs)
  expect_length(clicks(), 0L)   # popups were never enabled

  # popups on: the function knows the logo; a new motif refreshes it once
  enableMotifLogoPopups(obj, TRUE)
  expect_length(clicks(), 1L)
  expect_match(clicks()[[1]]$message$body, tr$motifLogos[[motif]], fixed = TRUE)
  displayTrack(obj, track)
  expect_length(clicks(), 1L)
  expect_length(list.files(tr$tracksDir, "png$"), 1L)
  motif2 <- "MotifDb::Hsapiens-HOCOMOCOv10-MEF2C_HUMAN.H10MO.C"
  tbl$name <- c(motif2, "fubar")
  displayTrack(obj, DataFrameAnnotationTrack("more motifs", tbl))
  expect_length(clicks(), 2L)
  for (m in c(motif, motif2))
    expect_match(clicks()[[2]]$message$body, tr$motifLogos[[m]], fixed = TRUE)
  # a name with a space: igv.js would cut it there, so label and key hold "_"
  spaced <- "MotifDb::Hsapiens-JASPAR_2014-JUN (var.2)-MA0489.1"
  tbl$name <- c(spaced, "a b")
  displayTrack(obj, DataFrameAnnotationTrack("spaced", tbl))
  beds <- Filter(function(m) identical(m$type, "loadBedTrackFromFile"), sent$msgs)
  label <- gsub(" ", "_", spaced, fixed = TRUE)
  bedPath <- file.path(igvShiny::get_tracks_dir(),
                       basename(beds[[length(beds)]]$message$bedFilepath))
  expect_identical(read.table(bedPath, sep = "\t")$V4, c(label, "a b"))
  expect_true(label %in% names(tr$motifLogos))
  expect_length(clicks(), 3L)
  # the user's own function is not replaced by a later track
  setTrackClickFunction(obj, list(arguments = "", body = "return 'mine';"))
  tr$motifLogos <- NULL
  displayTrack(obj, track)
  expect_length(clicks(), 4L)
  for (m in Filter(function(m) identical(m$type, "loadBedTrackFromFile"), sent$msgs))
    unlink(file.path(igvShiny::get_tracks_dir(), basename(m$message$bedFilepath)))
})

test_that("the motif popup body behaves in JS: img for tracks png, undefined otherwise", {
  skip_if(!nzchar(Sys.which("node")), "node not on PATH")
  f <- clickFakeIgvR()
  f$tr$motifLogos <- c("MotifDb::x" = "tracks/x.png")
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
    "const a = fn(track, [{name: 'name', value: 'MotifDb::x'}]);",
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

test_that("the motif logo function matches igv.js's \"Name\" popover field", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "node not available")
  f <- clickFakeIgvR()
  enableMotifLogoPopups(f$obj, TRUE)   # no logo drawn yet
  f$tr$motifLogos <- c("MotifDb::logo" = "tracks/logo.png")
  enableMotifLogoPopups(f$obj, TRUE)
  empty <- f$sent$msgs[[1]]$message$body
  body <- f$sent$msgs[[2]]$message$body
  js <- tempfile(fileext = ".js")
  on.exit(unlink(js), add = TRUE)
  # popoverData shaped as igv.js 3.8.4 emits it for a BED feature
  writeLines(c(
    sprintf("var fn = new Function('track', 'popoverData', %s);",
            jsonlite::toJSON(body, auto_unbox = TRUE)),
    "console.log(fn(null, [{name: 'Name', value: 'MotifDb::logo'}]));",
    "console.log(String(fn(null, [{name: 'Name', value: 'plain'}])));",
    sprintf("var none = new Function('track', 'popoverData', %s);",
            jsonlite::toJSON(empty, auto_unbox = TRUE)),
    "console.log(String(none(null, [{name: 'Name', value: 'length'}])));"), js)
  out <- system2(node, shQuote(js), stdout = TRUE)
  expect_identical(out, c("<img src='tracks/logo.png' width='300'/>", "undefined", "undefined"))
})
