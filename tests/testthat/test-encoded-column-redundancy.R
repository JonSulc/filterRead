real_and_encoded_dt <- function() {
  data.table::data.table(
    chr = c("chr1", "chr2"), pos = c(100L, 300L),
    chr_colon_pos = c("1:100", "2:300"),
    ref = c("A", "G"), alt = c("G", "A"), pval = c(0.1, 0.3)
  )
}

test_that("a fully-redundant encoded parent is demoted to a plain column", {
  fi <- local_file_interface(dt = real_and_encoded_dt(), build = "b38")
  expect_equal(
    column_names(fi),
    c("chr", "pos", "chr_colon_pos", "ref", "alt", "pval")
  )
  chr_colon_pos <- fi$column_info[input_name == "chr_colon_pos"]
  expect_true(is.null(chr_colon_pos$decoded_names[[1]]))
  expect_true(is.na(chr_colon_pos$array))
})

test_that(
  "resolve_post_processing spells chr bare and prefixed by a redundant parent",
  {
    fi <- local_file_interface(dt = real_and_encoded_dt(), build = "b38")
    expect_equal(
      resolve_post_processing(c("chr1", "chr2"), "chr", fi, to_write = TRUE),
      c("1", "2", "chr1", "chr2")
    )
  }
)

test_that("positional filtering works with a redundant encoded column", {
  fi <- local_file_interface(dt = real_and_encoded_dt(), build = "b38")
  result <- fi[chr == 1 & pos < 500]
  expect_equal(nrow(result), 1)
  expect_equal(result$pos, 100L)
})

test_that("the demoted parent is read through raw with no per-record split", {
  finterface <- local_file_interface(dt = real_and_encoded_dt(), build = "b38")
  materialization_awk <- emit_materialization_steps(finterface$column_info)
  expect_false(any(grepl("encoded1", unlist(materialization_awk))))
  result <- finterface[chr == 1 & pos < 500]
  expect_equal(result$chr_colon_pos, "1:100")
})

test_that("a partially-redundant parent keeps only the surviving child", {
  dt <- data.table::data.table(
    chr = c("chr1", "chr2"),
    chr_colon_pos = c("1:100", "2:300"),
    ref = c("A", "G"), alt = c("G", "A"), pval = c(0.1, 0.3)
  )
  fi <- local_file_interface(dt = dt, build = "b38")
  expect_equal(
    column_names(fi),
    c("chr", "chr_colon_pos", "pos", "ref", "alt", "pval")
  )
  expect_false(any(duplicated(column_names(fi))))
  pos_row <- fi$column_info[name == "pos"]
  expect_equal(nrow(pos_row), 1L)
  expect_equal(pos_row$awk_reference, "encoded1[2]")
  expect_equal(
    resolve_materialization_steps(fi$column_info)[action == "recode"] |>
      emit_step(column_info = fi$column_info),
    "$2 = $2 OFS encoded1[2]"
  )
  result <- fi[pos < 250]
  expect_equal(nrow(result), 1L)
  expect_equal(result$chr, "1")
})

test_that("a build-encoded parent beside real chr/pos keeps only build", {
  dt <- data.table::data.table(
    chr = c("chr1", "chr2"), pos = c(100L, 300L),
    MarkerName = c("b37-c1:100-123", "b37-c2:300-123"),
    ref = c("A", "G"), alt = c("G", "A"), pval = c(0.1, 0.3)
  )
  fi <- local_file_interface(dt = dt, build = "b38")
  expect_true("build" %in% column_names(fi))
  expect_false(any(duplicated(column_names(fi))))
  expect_equal(fi$column_info[name == "chr", awk_reference], "$1")
  expect_equal(fi$column_info[name == "pos", awk_reference], "$2")
  expect_equal(fi$column_info[name == "build", awk_reference], "encoded1[1]")
})

test_that("a parent splits once for a condition naming two of its columns", {
  finterface <- local_file_interface(
    dt = make_decoded_chr_stats(), build = "b38"
  )
  regions <- region_set(
    chr = "chr1", start = 1L, end = 5000000L, build = "b38"
  )
  command <- finterface[regions, return_only_cmd = TRUE]
  expect_length(gregexpr("split(", command, fixed = TRUE)[[1]], 1L)
  expect_match(
    command,
    paste0(
      'split($1, encoded1, ":")\n',
      '  if ((encoded1[1] == "1" || encoded1[1] == "chr1") && ',
      'encoded1[2] <= 5000000) {'
    ),
    fixed = TRUE
  )
})
