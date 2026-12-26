library(testthat)
library(httr)
library(curl)
library(progress)

if (!exists("GetSequences", mode = "function")) {
  r_dir <- if (file.exists(file.path("..", "..", "R", "GetSequences.R"))) {
    file.path("..", "..", "R")
  } else {
    "R"
  }
  source(file.path(r_dir, "HandleBadRequests.R"))
  source(file.path(r_dir, "GetSequences.R"))
}

test_that("GetSequences retrieves sequence data for Q9LMM8 without HTTP 400", {
  skip_on_cran()
  skip_if_not(curl::has_internet(), "Internet connection required for UniProt REST API")

  res <- expect_no_warning(GetSequences("Q9LMM8"))

  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 1L)
  expect_equal(rownames(res), "Q9LMM8")
  expect_true("Sequence" %in% colnames(res))
  expect_equal(nchar(res$Sequence[1]), res$Length[1])
  expect_true(all(c("Erroneous.gene.model.prediction", "Encoded.in") %in% colnames(res)))
})

test_that("GetSequences retrieves multiple accessions and writes CSV output", {
  skip_on_cran()
  skip_if_not(curl::has_internet(), "Internet connection required for UniProt REST API")

  out_dir <- tempfile("uniprotr_seq_")
  dir.create(out_dir)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  res <- expect_no_warning(GetSequences(c("Q9LMM8", "O14520"), directorypath = out_dir))

  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 2L)
  expect_equal(rownames(res), c("Q9LMM8", "O14520"))
  csv_path <- file.path(out_dir, "Sequences Information.csv")
  expect_true(file.exists(csv_path))
  expect_equal(nrow(read.csv(csv_path)), 2L)
})
