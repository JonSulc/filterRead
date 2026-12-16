test_that("Mixed-case ref/alt are upper-cased on read", {
  local_csv_file(
    "data.csv",
    dt = data.table::data.table(
      chr    = paste0("chr", 1:4),
      pos    = c(100L, 200L, 300L, 400L),
      ref    = c("a", "G", "c", "T"),
      alt    = c("G", "a", "T", "c"),
      effect = c(0.1, 0.2, 0.3, 0.4),
      pval   = c(0.01, 0.02, 0.03, 0.04)
    )
  )
  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  result <- finterface[]
  expect_equal(result$ref, c("A", "G", "C", "T"))
  expect_equal(result$alt, c("G", "A", "T", "C"))
})

test_that("Already-upper-case alleles round-trip identically", {
  dt <- data.table::data.table(
    chr    = paste0("chr", 1:4),
    pos    = c(100L, 200L, 300L, 400L),
    ref    = c("A", "G", "C", "T"),
    alt    = c("G", "A", "T", "C"),
    effect = c(0.1, 0.2, 0.3, 0.4),
    pval   = c(0.01, 0.02, 0.03, 0.04)
  )
  local_csv_file("data.csv", dt = dt)
  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  expect_equal(finterface[]$ref, dt$ref)
  expect_equal(finterface[]$alt, dt$alt)
})

test_that("allele1 and allele2 are upper-cased before ref is derived", {
  dt <- data.table::data.table(
    chr     = paste0("chr", 1:4),
    pos     = c(100L, 200L, 300L, 400L),
    allele1 = c("a", "G", "c", "T"),
    allele2 = c("G", "a", "T", "c"),
    alt     = c("G", "A", "T", "C"),
    effect  = c(0.1, 0.2, 0.3, 0.4),
    pval    = c(0.01, 0.02, 0.03, 0.04)
  )
  local_csv_file("data.csv", dt = dt)
  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  result <- finterface[]
  expect_equal(result$allele1, c("A", "G", "C", "T"))
  expect_equal(result$allele2, c("G", "A", "T", "C"))
  expect_equal(result$ref, c("A", "G", "C", "T"))
  expect_equal(head(finterface, 4L), result)
})

test_that("Filter literals on allele columns are upper-cased at parse time", {
  dt <- data.table::data.table(
    chr    = paste0("chr", 1:4),
    pos    = c(100L, 200L, 300L, 400L),
    ref    = c("a", "G", "c", "T"),
    alt    = c("G", "a", "T", "c"),
    effect = c(0.1, 0.2, 0.3, 0.4),
    pval   = c(0.01, 0.02, 0.03, 0.04)
  )
  local_csv_file("data.csv", dt = dt)
  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  # Lowercase RHS should still match the (uppercased) file values.
  result_lower <- finterface[ref == "a"]
  result_upper <- finterface[ref == "A"]
  expect_equal(result_lower$pos, 100L)
  expect_equal(result_upper$pos, 100L)
  # %in% RHS literals also normalize.
  result_in <- finterface[ref %in% c("a", "c")]
  expect_equal(sort(result_in$pos), c(100L, 300L))
})
