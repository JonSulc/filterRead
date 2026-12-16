test_that("SNPAlleles decodes as allele1 and allele2", {
  dt <- data.table::data.table(
    chr        = paste0("chr", 1:4),
    pos        = c(100L, 200L, 300L, 400L),
    SNPAlleles = c("A/G", "C/T", "G/A", "T/C"),
    effect     = c(0.1, 0.2, 0.3, 0.4),
    pval       = c(0.01, 0.02, 0.03, 0.04)
  )
  local_csv_file("data.csv", dt = dt)

  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  expect_equal(
    column_names(finterface),
    c("chr", "pos", "SNPAlleles", "allele1", "allele2", "effect", "pval")
  )
  result <- finterface[]
  expect_equal(result$allele1, c("A", "C", "G", "T"))
  expect_equal(result$allele2, c("G", "T", "A", "C"))
})

test_that("a condition on a decoded allele picks the records holding it", {
  dt <- data.table::data.table(
    chr        = paste0("chr", 1:4),
    pos        = c(100L, 200L, 300L, 400L),
    SNPAlleles = c("A/G", "C/T", "G/A", "T/C"),
    effect     = c(0.1, 0.2, 0.3, 0.4),
    pval       = c(0.01, 0.02, 0.03, 0.04)
  )
  local_csv_file("data.csv", dt = dt)

  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  expect_equal(finterface[allele1 == "A"]$pos, 100L)
  expect_equal(finterface[allele2 == "A"]$pos, 300L)
})

test_that("lower-case SNPAlleles inputs are upper-cased on output", {
  dt <- data.table::data.table(
    chr        = paste0("chr", 1:4),
    pos        = c(100L, 200L, 300L, 400L),
    SNPAlleles = c("a/g", "C/t", "g/A", "t/c"),
    effect     = c(0.1, 0.2, 0.3, 0.4),
    pval       = c(0.01, 0.02, 0.03, 0.04)
  )
  local_csv_file("data.csv", dt = dt)

  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  result <- finterface[]
  expect_equal(result$allele1, c("A", "C", "G", "T"))
  expect_equal(result$allele2, c("G", "T", "A", "C"))
})

test_that("SNPAlleles + SNPEffectAllele yields a single effect-driven ref/alt", {
  # MetaBrain carries both the unordered pair (SNPAlleles) and the effect
  # allele (SNPEffectAllele). alt must come from the effect allele and ref
  # from the other member, regardless of the order within SNPAlleles. The
  # second record has the effect allele FIRST in SNPAlleles to prove the
  # assignment is order-independent.
  dt <- data.table::data.table(
    Gene            = c("ENSG1", "ENSG2"),
    SNPChr          = c(1L, 1L),
    SNPPos          = c(12345L, 23456L),
    SNPAlleles      = c("A/G", "C/T"),
    SNPEffectAllele = c("G", "C"),
    MetaBeta        = c(0.2, -0.1),
    MetaSE          = c(0.03, 0.02),
    MetaP           = c(1e-9, 4e-7)
  )
  local_csv_file("data.tsv", dt = dt, sep = "\t")

  finterface <- new_file_interface("data.tsv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  expect_equal(sum(column_names(finterface) == "ref"), 1L)
  expect_equal(sum(column_names(finterface) == "alt"), 1L)

  result <- finterface[]
  expect_equal(result$ref, c("A", "T"))
  expect_equal(result$alt, c("G", "C"))

  expect_equal(finterface[alt == "C"]$pos, 23456L)
})

test_that("the ref derived from allele1 and allele2 reads back and filters", {
  dt <- data.table::data.table(
    chr = "chr1", pos = c(100L, 200L),
    allele1 = c("A", "C"), allele2 = c("G", "T"),
    alt = c("G", "T"), pval = c(0.1, 0.2)
  )
  local_csv_file("data.csv", dt = dt)
  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  expect_true(all(c("alt", "ref") %in% column_names(finterface)))
  result <- finterface[]
  expect_equal(result$alt, c("G", "T"))
  expect_equal(result$ref, c("A", "C"))
  expect_equal(finterface[ref == "A"]$pos, 100L)
  expect_equal(finterface[alt == "T"]$pos, 200L)
})

test_that(
  "a condition reads the derived ref whatever the effect allele is named",
  {
    finterface <- data.table::data.table(
      chr = "chr1", pos = c(100L, 200L),
      EA = c("G", "T"), allele1 = c("A", "C"), allele2 = c("G", "T")
    ) |>
      local_file_interface(dt = _)

    expect_equal(finterface[ref == "A"]$pos, 100L)
  }
)

test_that("a condition reads a derived allele whatever its inputs' case", {
  finterface <- data.table::data.table(
    chr = "1", pos = c(100L, 200L),
    allele1 = c("a", "c"), allele2 = c("g", "t"), alt = c("g", "c")
  ) |>
    local_file_interface(dt = _)

  expect_equal(finterface[ref == "T"]$pos, 200L)
})

test_that(
  "a derived allele reads back and filters whatever its inputs' quotes",
  {
    decoded_inputs <- data.table::data.table(
      chr = "1",
      pos = c(100L, 200L),
      SNPAlleles = c("A/G", "C/T"),
      SNPEffectAllele = c("G", "C")
    ) |>
      local_file_interface(filename = "decoded.csv", dt = _, quote = TRUE)
    expect_equal(decoded_inputs[]$ref, c("A", "T"))
    expect_equal(decoded_inputs[ref == "T"]$pos, 200L)

    field_inputs <- data.table::data.table(
      chr = "1",
      pos = c(100L, 200L),
      allele1 = c("A", "C"),
      allele2 = c("G", "T"),
      alt = c("G", "C")
    ) |>
      local_file_interface(filename = "fields.csv", dt = _, quote = TRUE)
    expect_equal(field_inputs[]$ref, c("A", "T"))
    expect_equal(field_inputs[ref == "T"]$pos, 200L)

    writeLines(
      c(
        "chr,pos,allele1,allele2,alt",
        "1,100,\"A\",G,G",
        "1,200,\"C\",T,C"
      ),
      "one_quoted.csv"
    )
    withr::defer(file.remove("one_quoted.csv"))
    one_quoted_input <- new_file_interface("one_quoted.csv", build = "b38") |>
      suppressMessages() |>
      withr::with_output_sink(new = "/dev/null")
    expect_equal(one_quoted_input[]$ref, c("A", "T"))
    expect_equal(one_quoted_input[ref == "A"]$pos, 100L)
  }
)
