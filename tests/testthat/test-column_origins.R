test_that("a field named as its standard column supplies it before a synonym", {
  finterface <- data.table::data.table(
    chr = "1", pos = c(100L, 200L), ref = c("A", "C"),
    alt = c("G", "T"), EA = c("A", "T"), OR = c(1.5, 2.5),
    odds_ratio = c(1.1, 1.2), pval = c(0.1, 0.2)
  ) |>
    local_file_interface(dt = _)

  expect_equal(
    names(head(finterface)),
    c("chr", "pos", "ref", "alt", "EA", "OR", "odds_ratio", "pval")
  )
  expect_equal(finterface[pval < 0.15]$alt, "G")
  expect_equal(finterface[pval < 0.15]$odds_ratio, 1.1)
})

test_that("only a standard column drops its chromosome prefix", {
  finterface <- data.table::data.table(
    chr = c("1", "2"), CHR = c("chr1", "chr2"), pos = c(100L, 200L)
  ) |>
    local_file_interface(dt = _)

  expect_equal(finterface[]$CHR, c("chr1", "chr2"))
})

test_that("a field outranks an encoded column decoding a non-standard name", {
  finterface <- data.table::data.table(
    MarkerName = c("b37-c1:100-123", "b37-c1:200-123"), build = c("x", "y"),
    pval = c(0.1, 0.2)
  ) |>
    local_file_interface(dt = _)

  expect_equal(
    finterface[pval < 0.15],
    data.table::data.table(
      MarkerName = "b37-c1:100-123", chr = "1", pos = 100L, build = "x",
      pval = 0.1
    )
  )
})

test_that("a duplicated column name is disambiguated on read", {
  finterface <- data.table::data.table(
    chr = "1", pos = c(100L, 200L), N = c(5L, 7L), N = c(6L, 8L),
    pval = c(0.1, 0.2)
  ) |>
    local_file_interface(dt = _)

  expect_equal(
    finterface[pval < 0.15],
    data.table::data.table(
      chr = "1", pos = 100L, N = 5L, N.1 = 6L, pval = 0.1
    )
  )
})

test_that("ref is derived from a decoded allele pair and alt", {
  finterface <- data.table::data.table(
    chr = "1", pos = c(100L, 200L), SNPAlleles = c("A/G", "C/T"),
    alt = c("G", "C"), pval = c(0.1, 0.2)
  ) |>
    local_file_interface(dt = _)

  expect_equal(
    names(head(finterface)),
    c("chr", "pos", "SNPAlleles", "allele1", "allele2", "alt", "ref", "pval")
  )
  expect_equal(finterface[]$ref, c("A", "T"))
  expect_equal(finterface[ref == "T"]$pos, 200L)
})

test_that("alt is derived from a decoded allele pair and ref", {
  finterface <- data.table::data.table(
    chr = "1", pos = c(100L, 200L), SNPAlleles = c("A/G", "C/T"),
    ref = c("G", "C"), pval = c(0.1, 0.2)
  ) |>
    local_file_interface(dt = _)

  expect_equal(
    names(head(finterface)),
    c("chr", "pos", "SNPAlleles", "allele1", "allele2", "ref", "alt", "pval")
  )
  expect_equal(finterface[]$alt, c("A", "T"))
  expect_equal(finterface[alt == "T"]$pos, 200L)
})

test_that("of two encoded columns decoding one name, the leftmost decodes it", {
  finterface <- data.table::data.table(
    chr_colon_pos = c("1:100", "2:200"), MarkerName = c("1:100", "2:200"),
    ref = c("A", "C"), alt = c("G", "T")
  ) |>
    local_file_interface(dt = _)

  expect_equal(
    names(head(finterface)),
    c("chr_colon_pos", "chr", "pos", "MarkerName", "ref", "alt")
  )
  expect_equal(finterface[chr == 2]$MarkerName, "2:200")
})

test_that("of two synonyms, the one the mapping lists first is renamed", {
  finterface <- data.table::data.table(
    chr = "1", pos = c(100L, 200L), ref = c("A", "C"),
    EA = c("A", "T"), SNPEffectAllele = c("G", "C"), pval = c(0.1, 0.2)
  ) |>
    local_file_interface(dt = _)

  expect_equal(
    names(head(finterface)),
    c("chr", "pos", "ref", "EA", "alt", "pval")
  )
  expect_equal(finterface[]$alt, c("G", "C"))
})
