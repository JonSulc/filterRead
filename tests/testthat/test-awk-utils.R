
test_that("increase_indent adds indentation after newlines", {
  expect_equal(increase_indent("line1"), "line1")
  expect_equal(increase_indent("line1\nline2"), "line1\n  line2")
  expect_equal(
    increase_indent("a\nb\nc"),
    "a\n  b\n  c"
  )
})

test_that("wrap_filename returns shell-quoted filename for non-gzipped", {
  fi <- list(filename = "test.txt", gzipped = FALSE)
  expect_equal(wrap_filename(fi), "'test.txt'")
})

test_that("wrap_filename uses process substitution for gzipped", {
  fi <- list(filename = "test.txt.gz", gzipped = TRUE)
  expect_equal(wrap_filename(fi), "<(zcat 'test.txt.gz')")
})

test_that("wrap_filename quotes paths with spaces", {
  fi <- list(filename = "with space.txt", gzipped = FALSE)
  expect_equal(wrap_filename(fi), "'with space.txt'")
  fi_gz <- list(filename = "with space.txt.gz", gzipped = TRUE)
  expect_equal(wrap_filename(fi_gz), "<(zcat 'with space.txt.gz')")
})
