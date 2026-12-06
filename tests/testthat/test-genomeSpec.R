# offline behaviour: httr::HEAD raises an error when the host cannot be reached.
# HEAD is mocked to do exactly that, so these tests never touch the network.
offline_head <- function(url, ...) stop("Could not resolve host")

test_that("url.exists returns FALSE (not an error) for an unreachable url", {
  local_mocked_bindings(HEAD = offline_head, .package = "httr")
  expect_false(url.exists("https://igv.org/genomes/genomes.json"))
})

test_that("url.exists rejects a non-character or vector argument", {
  expect_error(url.exists(42))
  expect_error(url.exists(c("https://a.org", "https://b.org")))
})

test_that("stock genome list falls back to the built-in offerings offline", {
  local_mocked_bindings(HEAD = offline_head, .package = "httr")
  expect_identical(
    currently.supported.stock.genomes(test = FALSE),
    c("hg38", "hg19", "mm10", "tair10", "rhos", "custom", "dm6", "sacCer3")
  )
})

test_that("parseAndValidateGenomeSpec validates a stock genome offline", {
  local_mocked_bindings(HEAD = offline_head, .package = "httr")
  options <- parseAndValidateGenomeSpec("hg38", "APOE")
  expect_true(options$validated)
  expect_identical(options$genomeName, "hg38")
})

test_that("parseAndValidateGenomeSpec validates local custom genome files", {
  fasta.file <- system.file(package = "igvR", "extdata", "sarsGenome",
                            "Sars_cov_2.ASM985889v3.dna.toplevel.fa")
  fastaIndex.file <- paste0(fasta.file, ".fai")
  skip_if_not(file.exists(fasta.file) && file.exists(fastaIndex.file))
  options <- parseAndValidateGenomeSpec(
    genomeName = "SARS-CoV-2", initialLocus = "all", stockGenome = FALSE,
    dataMode = "localFiles", fasta = fasta.file, fastaIndex = fastaIndex.file)
  expect_true(options$validated)
  expect_false(options$stockGenome)
})

test_that("parseAndValidateGenomeSpec is igvShiny's, re-exported (no masking)", {
  skip_if_not_installed("igvShiny")
  expect_identical(igvR::parseAndValidateGenomeSpec,
                   igvShiny::parseAndValidateGenomeSpec)
  expect_identical(environmentName(environment(igvR::parseAndValidateGenomeSpec)),
                   "igvShiny")
})
