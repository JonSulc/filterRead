test_that("Basic filter_condition initialization", {
  finterface <- local_file_interface()
  expect_error(
    new_filter_condition(rlang::quo(x < 3), finterface = finterface),
    "Cannot build a filter_condition from"
  )
  expect_error(
    new_filter_condition(rlang::quo(x > 3), finterface = finterface),
    "Cannot build a filter_condition from"
  )
  expect_error(
    new_filter_condition(rlang::quo(x <= 3), finterface = finterface),
    "Cannot build a filter_condition from"
  )
  expect_error(
    new_filter_condition(rlang::quo(x >= 3), finterface = finterface),
    "Cannot build a filter_condition from"
  )
  expect_error(
    new_filter_condition(rlang::quo(x == 3), finterface = finterface),
    "Cannot build a filter_condition from"
  )

  context <- {
    env <- new.env(parent = emptyenv())
    env$finterface <- finterface
    env$env <- environment()
    env
  }

  expect_equal(
    new_filter_condition(rlang::quo(num < 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(lt_filter_condition(num, 3)),
      class = c("lt_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num > 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(gt_filter_condition(num, 3)),
      class = c("gt_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num <= 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(lte_filter_condition(num, 3)),
      class = c("lte_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num >= 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(gte_filter_condition(num, 3)),
      class = c("gte_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num == 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(eq_filter_condition(num, 3)),
      class = c("eq_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
})

test_that("Basic filter_condition initialization works with column names", {
  finterface <- local_file_interface()
  expect_no_error(new_filter_condition(rlang::quo(num < 3),
    finterface = finterface
  ))
  expect_no_error(new_filter_condition(rlang::quo(num > 3),
    finterface = finterface
  ))
  expect_no_error(new_filter_condition(rlang::quo(num <= 3),
    finterface = finterface
  ))
  expect_no_error(new_filter_condition(rlang::quo(num >= 3),
    finterface = finterface
  ))
  expect_no_error(new_filter_condition(rlang::quo(num == 3),
    finterface = finterface
  ))

  context <- {
    env <- new.env(parent = emptyenv())
    env$finterface <- finterface
    env$env <- environment()
    env
  }

  expect_equal(
    new_filter_condition(rlang::quo(num < 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(lt_filter_condition(num, 3)),
      class = c("lt_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num > 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(gt_filter_condition(num, 3)),
      class = c("gt_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num <= 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(lte_filter_condition(num, 3)),
      class = c("lte_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num >= 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(gte_filter_condition(num, 3)),
      class = c("gte_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(num == 3),
      finterface = finterface
    ),
    structure(
      rlang::quo(eq_filter_condition(num, 3)),
      class = c("eq_filter_condition", "filter_condition", "quosure", "formula"),
      context = context,
      build = "b38"
    )
  )
})

test_that("Passing variables or complex objects works", {
  finterface <- local_summary_stats_interface()
  my_chr <- 3
  expect_equal(
    new_filter_condition(rlang::quo(chr == my_chr),
      finterface = finterface
    ),
    new_filter_condition(rlang::quo(chr == 3),
      finterface = finterface
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(chr == 2 * my_chr),
      finterface = finterface
    ),
    new_filter_condition(rlang::quo(chr == 6),
      finterface = finterface
    )
  )
})

test_that("Quoted values are handled correctly", {
  finterface <- local_file_interface(quote = TRUE)
  expect_equal(
    new_filter_condition(rlang::quo(char == "a"),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$1 == \"\\\"a\\\"\"")
  )
  expect_equal(
    new_filter_condition(rlang::quo(num == "a"),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$2 == \"a\"")
  )


  test_in_fc(
    rlang::quo(char %in% c("a", 1)),
    finterface = finterface,
    expected_condition = "($1 in var%s)",
    file_contents = sprintf("\"%s\"", c("a", 1))
  )
  test_in_fc(
    rlang::quo(num %in% c("a", 1)),
    finterface = finterface,
    expected_condition = "($2 in var%s)",
    file_contents = c("a", 1)
  )
})

test_that("Prefixes are handled properly", {
  finterface <- local_file_interface(prefix = list(char = "test"))
  expect_equal(
    new_filter_condition(
      rlang::quo(char == 1),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$1 == \"test1\"")
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(char == "test1"),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$1 == \"test1\"")
  )

  test_in_fc(
    rlang::quo(num %in% 1:3),
    finterface = finterface,
    expected_condition = "($2 in var%s)",
    file_contents = as.character(1:3)
  )
  test_in_fc(
    rlang::quo(char %in% 1:3),
    finterface = finterface,
    expected_condition = "($1 in var%s)",
    file_contents = paste0("test", 1:3)
  )
  test_in_fc(
    rlang::quo(char %in% paste0("test", 1:3)),
    finterface = finterface,
    expected_condition = "($1 in var%s)",
    file_contents = paste0("test", 1:3)
  )
})

test_that("And-block detection works", {
  finterface <- local_summary_stats_interface()
  expect_true(is_and_block(1))
  expect_true(is_and_block("1"))
  expect_true(
    is_and_block(new_filter_condition(
      rlang::quo(chr == 1),
      finterface
    ))
  )
  expect_true(
    is_and_block(new_filter_condition(
      rlang::quo(pos < 1),
      finterface
    ))
  )
  expect_true(
    is_and_block(new_filter_condition(
      rlang::quo(123 < pos & pos < 456),
      finterface
    ))
  )
  expect_true(
    is_and_block(new_filter_condition(
      rlang::quo(chr == 1 & 123 < pos & pos < 456),
      finterface
    ))
  )

  expect_false(
    is_and_block(new_filter_condition(
      rlang::quo(chr == 1 | 123 < pos & pos < 456),
      finterface
    ))
  )
  expect_false(
    is_and_block(new_filter_condition(
      rlang::quo(chr == 1 & 123 < pos | pos < 456),
      finterface
    ))
  )
  # The position operands give a full region set, absorbing chr1
  expect_true(
    is_and_block(new_filter_condition(
      rlang::quo(chr == 1 | 123 < pos | pos < 456),
      finterface
    ))
  )
})

test_that("Genomic position conditions are correctly detected", {
  expect_true(is_genomic_symbol(rlang::quo(chr)))
  expect_true(is_genomic_symbol(rlang::quo(pos)))
  expect_false(is_genomic_symbol(rlang::quo(ref)))
  expect_false(is_genomic_symbol(1))

  finterface <- local_summary_stats_interface()

  expect_false(
    has_chromosome_condition(
      new_filter_condition(
        rlang::quo(NULL),
        finterface
      )
    )
  )
  expect_false(
    has_chromosome_condition(
      new_filter_condition(
        rlang::quo(ref == "A"),
        finterface
      )
    )
  )
  expect_false(
    has_chromosome_condition(
      new_filter_condition(
        rlang::quo(pval < .05),
        finterface
      )
    )
  )
  expect_false(
    has_chromosome_condition(
      new_filter_condition(
        rlang::quo(123 < pos & pos < 456 & pval < .05),
        finterface
      )
    )
  )
  expect_true(
    has_chromosome_condition(
      new_filter_condition(
        rlang::quo(chr == 1 & 123 < pos & pos < 456 & pval < .05),
        finterface
      )
    )
  )
  expect_true(
    has_chromosome_condition(
      new_filter_condition(
        rlang::quo(chr == 1 | 123 < pos & pos < 456 & pval < .05),
        finterface
      )
    )
  )

  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1),
        finterface
      )
    )
  )
  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(pos < 1),
        finterface
      )
    )
  )
  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(123 < pos & pos < 456),
        finterface
      )
    )
  )
  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 & 123 < pos & pos < 456),
        finterface
      )
    )
  )
  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 | 123 < pos & pos < 456),
        finterface
      )
    )
  )
  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 & 123 < pos | pos < 456),
        finterface
      )
    )
  )
  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 | 123 < pos | pos < 456),
        finterface
      )
    )
  )
  expect_false(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(ref == "A"),
        finterface
      )
    )
  )
  expect_false(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(pval < .05),
        finterface
      )
    )
  )
  expect_true(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 & (pos < 123 | 345 < pos)),
        finterface
      )
    )
  )
  expect_false(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(123 < pos & pos < 456 & pval < .05),
        finterface
      )
    )
  )
  expect_false(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 & 123 < pos & pos < 456 & pval < .05),
        finterface
      )
    )
  )
  expect_false(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 | 123 < pos & pos < 456 & pval < .05),
        finterface
      )
    )
  )
  expect_false(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 & 123 < pos | pos < 456 & pval < .05),
        finterface
      )
    )
  )
  expect_false(
    is_pure_genomic_condition(
      new_filter_condition(
        rlang::quo(chr == 1 | 123 < pos | pos < 456 & pval < .05),
        finterface
      )
    )
  )
})

test_that("Parenthesis stripping works", {
  finterface <- local_summary_stats_interface()

  expect_equal(
    new_filter_condition(
      rlang::quo((chr == 1)),
      finterface
    )[[1]],
    as.symbol("lp_filter_condition")
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(chr == 1),
      finterface
    ) |>
      length(),
    0
  )
  expect_equal(
    new_filter_condition(
      rlang::quo((chr == 1)),
      finterface
    ) |>
      strip_parentheses(),
    new_filter_condition(
      rlang::quo(chr == 1),
      finterface
    )
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(((chr == 1))),
      finterface
    ) |>
      strip_parentheses(recursive = TRUE),
    new_filter_condition(
      rlang::quo(chr == 1),
      finterface
    )
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(((chr == 1))),
      finterface
    ) |>
      strip_parentheses(recursive = FALSE),
    new_filter_condition(
      rlang::quo(chr == 1),
      finterface
    )
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(((chr == 1) & (123 < pos & pos < 234))),
      finterface
    ) |>
      strip_parentheses(recursive = FALSE) |>
      rlang::get_expr(),
    new_filter_condition(
      rlang::quo((chr == 1) & (123 < pos & pos < 234)),
      finterface
    ) |>
      rlang::get_expr()
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(((chr == 1) & (pos < 123 | 234 < pos))),
      finterface
    ) |>
      strip_parentheses(recursive = TRUE),
    new_filter_condition(
      rlang::quo(chr == 1 & pos < 123 | chr == 1 & 234 < pos),
      finterface
    )
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(((chr == 1) & (123 < pos & pos < 234))),
      finterface
    ) |>
      strip_parentheses(recursive = FALSE) |>
      rlang::get_expr(),
    new_filter_condition(
      rlang::quo((chr == 1) & (123 < pos & pos < 234)),
      finterface
    ) |>
      rlang::get_expr()
  )
})

test_that("unconstrained | unconstrained is not an or_filter_condition", {
  finterface <- local_summary_stats_interface()
  context <- {
    env <- new.env(parent = emptyenv())
    env$finterface <- finterface
    env
  }
  fcondition1 <- unconstrained_condition(context = context)
  fcondition2 <- unconstrained_condition(
    context = attr(fcondition1, "context")
  )
  expect_equal(
    class(fcondition1 | fcondition2),
    c("filter_condition", "list")
  )
})

test_that("AND code block handling works", {
  finterface <- local_summary_stats_interface()
  expect_no_error(
    new_filter_condition(
      rlang::quo(chr == 1 | chr == 2),
      finterface
    ) |>
      emit_condition()
  )
  expect_no_error(
    new_filter_condition(
      rlang::quo(pval < .05 & (chr == 1 | chr == 2)),
      finterface
    ) |>
      emit_condition()
  )
})

test_that("genomic_constraint returns the condition's region set", {
  finterface <- local_summary_stats_interface()
  expect_equal(
    new_filter_condition(
      rlang::quo(chr == 1 & 123 <= pos & pos <= 234),
      finterface,
      build = NULL
    ) |>
      genomic_constraint(),
    new_region_set(chr = "1", start = 123, end = 234)
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(123 <= pos & pos <= 234),
      finterface
    ) |>
      genomic_constraint(),
    new_region_set(start = 123, end = 234)
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(chr == 1 & 123 < pos & pos < 234),
      finterface
    ) |>
      genomic_constraint(),
    new_region_set(chr = "1", start = 124, end = 233)
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(chr < 2 & 123 < pos & pos < 234),
      finterface
    ) |>
      genomic_constraint(),
    new_region_set(chr = "1", start = 124, end = 233)
  )
  expect_equal(
    new_filter_condition(
      rlang::quo(chr == 1 & 123 <= pos & pos <= 234 |
        chr == "X" & 21 <= pos & pos <= 42),
      finterface
    ) |>
      genomic_constraint(),
    new_region_set(
      chr = c("1", "X"),
      start = c(123, 21),
      end = c(234, 42)
    )
  )
  expect_equal(
    new_filter_condition(
      rlang::quo((chr == 1 | chr == "X") & 123 <= pos & pos <= 234),
      finterface
    ) |>
      genomic_constraint(),
    new_region_set(
      chr = c("1", "X"),
      start = 123,
      end = 234
    )
  )
  expect_equal(
    new_filter_condition(
      rlang::quo((chr == 1 & chr == "X") & 123 <= pos & pos <= 234),
      finterface
    ) |>
      genomic_constraint(),
    empty_region_set()
  )
  expect_equal(
    new_filter_condition(
      rlang::quo((chr == 1 | chr == "X") & 234 <= pos & pos <= 123),
      finterface
    ) |>
      genomic_constraint(),
    empty_region_set()
  )
  expect_equal(
    new_filter_condition(
      rlang::quo((chr == 1 | chr == "X") &
        42 < pos & 123 <= pos &
        pos <= 234 & pos < 512),
      finterface
    ) |>
      genomic_constraint(),
    new_region_set(
      chr = c("1", "X"),
      start = 123,
      end = 234
    )
  )
})

# Tests consolidated from test-filter_condition_internal.R
test_that("Quoting works properly", {
  expect_equal(
    resolve_quotes(1, FALSE),
    1
  )
  expect_equal(
    resolve_quotes("a", FALSE),
    "\"a\""
  )
  expect_equal(
    resolve_quotes(1, TRUE),
    "\"\\\"1\\\"\""
  )
  expect_equal(
    resolve_quotes("a", TRUE),
    "\"\\\"a\\\"\""
  )

  expect_equal(
    resolve_quotes_to_write(1, FALSE),
    1
  )
  expect_equal(
    resolve_quotes_to_write("a", FALSE),
    "a"
  )
  expect_equal(
    resolve_quotes_to_write(1, TRUE),
    "\"1\""
  )
  expect_equal(
    resolve_quotes_to_write("a", TRUE),
    "\"a\""
  )
})

# Tests consolidated from test-fc_condition_functions.R
test_that("Parsing to command line works", {
  finterface <- local_file_interface()
  expect_equal(
    new_filter_condition(rlang::quo(num < 3),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$2 < 3")
  )
  expect_equal(
    new_filter_condition(rlang::quo(num > 3),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$2 > 3")
  )
  expect_equal(
    new_filter_condition(rlang::quo(num <= 3),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$2 <= 3")
  )
  expect_equal(
    new_filter_condition(rlang::quo(num >= 3),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$2 >= 3")
  )
  expect_equal(
    new_filter_condition(rlang::quo(num == 3),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$2 == 3")
  )
  expect_equal(
    new_filter_condition(rlang::quo(char == "a"),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(condition = "$1 == \"a\"")
  )

  expect_equal(
    new_filter_condition(rlang::quo(char < 3 | num > 42),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(
      variable_arrays = NULL,
      condition = "$1 < 3 || $2 > 42",
      additional_files = NULL,
      called_step_names = NULL
    )
  )
  expect_equal(
    new_filter_condition(rlang::quo(char < 3 & num > 42),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(
      variable_arrays = NULL,
      condition = "$1 < 3 && $2 > 42",
      additional_files = NULL,
      called_step_names = NULL
    )
  )
})

test_that("%in% parsing works", {
  local_awk()
  finterface <- local_file_interface()
  expect_equal(
    new_filter_condition(
      rlang::quo(char %in% letters[1:5]),
      finterface = finterface
    ),
    structure(
      {
        fcall <- rlang::quo(in_filter_condition(char))
        fexpr <- rlang::get_expr(fcall)
        fexpr[[3]] <- c("a", "b", "c", "d", "e")
        rlang::set_expr(fcall, fexpr)
      },
      class = c("in_filter_condition", "filter_condition", "quosure", "formula"),
      context = {
        env <- new.env(parent = emptyenv())
        env$finterface <- finterface
        env$env <- environment()
        env
      },
      build = "b38"
    )
  )

  test_in_fc(rlang::quo(char %in% letters[1:5]),
    finterface         = finterface,
    expected_condition = "($1 in var%s)",
    file_contents      = letters[1:5]
  )

  expect_true(
    grepl(
      paste0(
        "^awk 'BEGIN\\{\n",
        "  FS = \",\"\n",
        "  OFS = \",\"\n",
        "\\}\n",
        "\\{\n",
        "  if \\(FILENAME == \\\"[^\\\"]+/file([a-f0-9]+)\\\"\\) \\{\n",
        "    var\\1\\[\\$0\\] = 1\n",
        "    next\n",
        "  \\}\n",
        "  else \\{\n",
        "    if \\(FNR == 1\\) next\n",
        "    if \\(\\(\\$1 in var\\1\\)\\) \\{\n",
        "      print \\$0\n",
        "    \\}\n",
        "  \\}\n",
        "\\}' '[^']+/file\\1' 'data\\.csv'"
      ),
      new_filter_condition(
        rlang::quo(char %in% letters[1:5]),
        finterface = finterface
      ) |>
        fcondition_to_awk(use_progfile = FALSE)
    )
  )
})

test_that("Parentheses work as expected", {
  finterface <- local_file_interface()
  expect_equal(
    new_filter_condition(
      rlang::quo((num < 3 & char == "a")),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(
      variable_arrays   = NULL,
      condition         = "($2 < 3 && $1 == \"a\")",
      additional_files  = NULL,
      called_step_names = NULL
    )
  )
  expect_equal(
    new_filter_condition(
      rlang::quo((num < 3 & char == "a") | (123 < num & num < 234 & char == "b")),
      finterface = finterface
    ) |>
      emit_non_genomic_condition(finterface = finterface),
    list(
      variable_arrays = NULL,
      condition = "($2 < 3 && $1 == \"a\") || (123 < $2 && $2 < 234 && $1 == \"b\")",
      additional_files = NULL,
      called_step_names = NULL
    )
  )

  test_in_fc(
    rlang::quo((num < 3 & char == "a") | (num < 12 & char %in% letters[1:3])),
    finterface = finterface,
    expected_condition = "($2 < 3 && $1 == \"a\") || ($2 < 12 && ($1 in var%s))",
    file_contents = letters[1:3]
  )

  test_in_fc(
    rlang::quo((num < 3 & char == "a") |
      (123 < num & num < 234 & char == "b") |
      (num < 12 & char %in% letters[1:3])),
    finterface = finterface,
    expected_condition = paste(
      "($2 < 3 && $1 == \"a\")",
      "|| (123 < $2 && $2 < 234 && $1 == \"b\")",
      "|| ($2 < 12 && ($1 in var%s))"
    ),
    file_contents = letters[1:3]
  )

  test_in_fc(
    rlang::quo((num < 3 & char == "a") |
      (num < 12 & char %in% letters[1:3]) |
      (123 < num & num < 234 & char == "b")),
    finterface = finterface,
    expected_condition = paste(
      "($2 < 3 && $1 == \"a\")",
      "|| ($2 < 12 && ($1 in var%s))",
      "|| (123 < $2 && $2 < 234 && $1 == \"b\")"
    ),
    file_contents = letters[1:3]
  )

  test_in_fc(
    rlang::quo((3 <= num | num %in% c("a", 1)) & num <= 5),
    finterface = finterface,
    expected_condition = "(3 <= $2 || ($2 in var%s)) && $2 <= 5",
    file_contents = c("a", 1)
  )
})

# Tests for new_filter_condition.region_set constructor
test_that("new_filter_condition.region_set creates filter from regions", {
  finterface <- local_summary_stats_interface(build = "b36")

  gr <- new_region_set(
    chr = "1",
    start = 100,
    end = 200,
    build = "b36"
  )

  fc <- new_filter_condition(gr, finterface)

  expect_true(is.filter_condition(fc))
  expect_equal(build(fc), "b36")
  expect_equal(genomic_constraint(fc), gr)
})

test_that("new_filter_condition.region_set handles build parameter", {
  finterface <- local_summary_stats_interface(build = "b36")

  gr <- new_region_set(
    chr = "1",
    start = 100,
    end = 200,
    build = "b37"
  )

  # With explicit build = NULL, should use finterface build
  fc <- new_filter_condition(gr, finterface, build = NULL)
  expect_equal(build(fc), "b36")

  # With explicit build, should liftover the regions
  fc_lifted <- new_filter_condition(gr, finterface, build = "b38")
  expect_equal(build(fc_lifted), "b38")
})

test_that("new_filter_condition.region_set works with multiple regions", {
  finterface <- local_summary_stats_interface(build = "b36")

  gr <- new_region_set(
    chr = c("1", "2"),
    start = c(100, 500),
    end = c(200, 600),
    build = "b36"
  )

  fc <- new_filter_condition(gr, finterface)

  expect_true(is.filter_condition(fc))
  expect_equal(nrow(genomic_constraint(fc)), 2)
})

test_that("new_filter_condition.region_set handles empty regions", {
  finterface <- local_summary_stats_interface()

  empty_gr <- empty_region_set(build = "b36")

  fc <- new_filter_condition(empty_gr, finterface)

  expect_true(is.filter_condition(fc))
  expect_equal(nrow(genomic_constraint(fc)), 0)
})

test_that("new_filter_condition.name evaluates name to get value", {
  finterface <- local_summary_stats_interface(build = "b36")

  gr <- new_region_set(
    chr = "1",
    start = 100,
    end = 200,
    build = "b36"
  )

  fc <- new_filter_condition(rlang::quo(gr), finterface)

  expect_true(is.filter_condition(fc))
  expect_equal(genomic_constraint(fc), gr)
})

test_that("get_used_columns fuctions within nested conditions", {
  finterface <- local_summary_stats_interface()
  fcondition <- new_filter_condition(
    rlang::quo((chr == 1 | pval < .05) | (alt == "A" & ref == "C")),
    finterface
  )
  expect_equal(
    sort(get_used_columns(fcondition)),
    sort(c("alt", "chr", "pval", "ref"))
  )
})

test_that("Not-equal operator works with numeric values", {
  finterface <- local_file_interface()

  expect_no_error(new_filter_condition(
    rlang::quo(num != 3),
    finterface = finterface
  ))

  fc <- new_filter_condition(rlang::quo(num != 3), finterface = finterface)
  expect_equal(fc[[1]], as.symbol("neq_filter_condition"))
  expect_s3_class(fc, "neq_filter_condition")

  result <- emit_non_genomic_condition(fc, finterface = finterface)
  expect_equal(result$condition, "$2 != 3")
})

test_that("Not-equal operator works with string values", {
  finterface <- local_file_interface()

  fc <- new_filter_condition(
    rlang::quo(char != "a"),
    finterface = finterface
  )
  expect_equal(fc[[1]], as.symbol("neq_filter_condition"))

  result <- emit_non_genomic_condition(fc, finterface = finterface)
  expect_equal(result$condition, "$1 != \"a\"")
})

test_that("Not-equal operator works with quoted values", {
  finterface <- local_file_interface(quote = TRUE)

  result <- new_filter_condition(
    rlang::quo(char != "a"),
    finterface = finterface
  ) |>
    emit_non_genomic_condition(finterface = finterface)
  expect_equal(result$condition, "$1 != \"\\\"a\\\"\"")
})

test_that("Not-equal operator combines with other conditions", {
  finterface <- local_file_interface()

  fc <- new_filter_condition(
    rlang::quo(num != 3 & char != "a"),
    finterface = finterface
  )
  result <- emit_non_genomic_condition(fc, finterface = finterface)
  expect_equal(result$condition, "$2 != 3 && $1 != \"a\"")

  fc_or <- new_filter_condition(
    rlang::quo(num != 3 | char == "a"),
    finterface = finterface
  )
  result_or <- emit_non_genomic_condition(fc_or, finterface = finterface)
  expect_equal(result_or$condition, "$2 != 3 || $1 == \"a\"")
})

test_that("Not-equal operator works with genomic conditions", {
  finterface <- local_summary_stats_interface(prefixes = c(chr = "chr"))
  expect_setequal(
    unique(finterface[chr != 1]$chr),
    as.character(2:22)
  )
})

test_that("Complement-stored region_set combines with non-genomic", {
  finterface <- local_summary_stats_interface(prefixes = c(chr = "chr"))
  result <- finterface[chr != 1 & 5000 < pos]
  expect_false("1" %in% unique(result$chr))
  expect_true(all(5000 < result$pos))
})

test_that("pos %in% set keeps exactly the listed positions", {
  dt <- data.table::data.table(
    chr  = paste0("chr", c(1L, 1L, 1L, 2L)),
    pos  = c(12345L, 23456L, 88888L, 12345L),
    ref  = c("A", "C", "A", "A"),
    alt  = c("G", "T", "T", "C"),
    pval = c(1e-9, 4e-7, 2e-3, 1e-5)
  )
  local_csv_file("data.csv", dt = dt)
  finterface <- new_file_interface("data.csv", build = "b38") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")

  expect_setequal(
    finterface[pos %in% c(12345, 23456)]$pos,
    c(12345L, 23456L)
  )
  # The chr2:12345 record matches pos but must be excluded by the chr term.
  expect_equal(
    finterface[chr == "chr1" & pos %in% c(12345, 23456)][, .(chr, pos)],
    data.table::data.table(
      chr = c("1", "1"),
      pos = c(12345L, 23456L)
    )
  )
})

test_that("Two complement-stored chromosome conditions combine via AND", {
  finterface <- local_summary_stats_interface(prefixes = c(chr = "chr"))
  expect_setequal(
    unique(finterface[chr != 1 & chr != 2]$chr),
    as.character(3:22)
  )
})

test_that("Mixing directly and complement-stored chromosome conditions", {
  finterface <- local_summary_stats_interface(prefixes = c(chr = "chr"))
  # Contradiction: dropping either side leaves a non-empty result.
  expect_equal(nrow(finterface[chr == 1 & chr != 1]), 0)
  # Tautology: dropping either side removes a chromosome from the set.
  expect_setequal(
    unique(finterface[chr == 1 | chr != 1]$chr),
    as.character(1:22)
  )
})

test_that("emit_genomic_constraint honors the complement bit", {
  finterface <- local_summary_stats_interface(prefixes = c(chr = "chr"))
  fc_complement <- new_filter_condition(rlang::quo(chr != 1), finterface)
  fc_direct <- new_filter_condition(rlang::quo(chr == 1), finterface)
  cond_complement <- emit_condition(
    fc_complement,
    finterface = finterface
  )$condition
  cond_direct <- emit_condition(
    fc_direct,
    finterface = finterface
  )$condition
  expect_equal(cond_complement, sprintf("!(%s)", cond_direct))
})

# Under library()/installed loading the internal *_filter_condition
# constructors live in a sealed namespace, not on the user's search path, so
# emit_non_genomic_condition must resolve them in filterRead's namespace
# rather than the quosure's captured environment. Parenting the capture env
# at baseenv() reproduces that condition under devtools::load_all() too,
# where everything is otherwise reachable from the global environment.
test_that("emit_non_genomic_condition resolves an atomic constructor", {
  finterface <- local_file_interface()
  user_env <- new.env(parent = baseenv())
  user_env$wanted <- c("a", "b")

  test_in_fc(
    rlang::new_quosure(quote(char %in% wanted), user_env),
    finterface = finterface,
    expected_condition = "($1 in var%s)",
    file_contents = c("a", "b")
  )
})

test_that("emit_non_genomic_condition resolves nested constructors", {
  # The outer-quosure-only strip leaves nested quosures carrying the capture
  # env, so composite conditions still fail to resolve their constructors
  # there. This guards the whole tree, not just its head.
  finterface <- local_file_interface()
  user_env <- new.env(parent = baseenv())
  user_env$wanted <- c("a", "b")
  user_env$cutoff <- 3

  test_in_fc(
    rlang::new_quosure(quote(char %in% wanted & num <= cutoff), user_env),
    finterface = finterface,
    expected_condition = "($1 in var%s) && $2 <= 3",
    file_contents = c("a", "b")
  )
})

test_that("new_filter_condition stores a {finterface, env} context", {
  finterface <- local_file_interface(build = "b38")

  quosure <- rlang::quo(num < 3)
  quosure_fcondition <- new_filter_condition(quosure, finterface)
  quosure_context <- attr(quosure_fcondition, "context")
  expect_identical(quosure_context$finterface, finterface)
  expect_identical(quosure_context$env, rlang::quo_get_env(quosure))

  regions <- new_region_set(chr = "1", start = 100, end = 200,
    build = "b38")
  regions_fcondition <- new_filter_condition(regions, finterface)
  regions_context <- attr(regions_fcondition, "context")
  expect_identical(regions_context$finterface, finterface)
  expect_null(regions_context$env)
})

test_that("build resolves from the interface without an explicit build", {
  finterface <- local_file_interface(build = "b37")
  fcondition <- new_filter_condition(rlang::quo(num < 3), finterface)
  expect_equal(build(fcondition), "b37")
})

test_that("non-literal RHS is evaluated from the caller environment", {
  finterface <- local_file_interface()
  threshold <- 3
  expect_equal(
    new_filter_condition(rlang::quo(num == threshold), finterface) |>
      emit_non_genomic_condition(finterface = finterface),
    new_filter_condition(rlang::quo(num == 3), finterface) |>
      emit_non_genomic_condition(finterface = finterface)
  )
})

test_that("new_filter_condition evaluates a bare name in the caller frame", {
  finterface <- local_summary_stats_interface(build = "b36")

  regions <- new_region_set(chr = "1", start = 100, end = 200,
    build = "b36")

  fcondition <- new_filter_condition(as.name("regions"), finterface)

  expect_true(is.filter_condition(fcondition))
  expect_equal(genomic_constraint(fcondition), regions)
})

test_that("as_fc_context normalizes an interface and is idempotent", {
  finterface <- local_file_interface(build = "b38")
  quosure <- rlang::quo(num < 3)

  context <- as_fc_context(finterface, quosure)
  expect_true(is.environment(context))
  expect_identical(context$finterface, finterface)
  expect_identical(context$env, rlang::quo_get_env(quosure))

  regions <- new_region_set(chr = "1", start = 1, end = 2, build = "b38")
  regions_context <- as_fc_context(finterface, regions)
  expect_identical(regions_context$finterface, finterface)
  expect_null(regions_context$env)

  expect_identical(as_fc_context(context, quosure), context)
})

test_that("new_filter_condition errors on an unconvertible value", {
  finterface <- local_file_interface()
  expect_error(
    new_filter_condition(42, finterface),
    "Cannot build a filter_condition"
  )
})

test_that("finterface[x] errors clearly when x holds an unconvertible value", {
  finterface <- local_file_interface()
  not_a_condition <- 42
  expect_error(
    finterface[not_a_condition],
    "Cannot build a filter_condition"
  )
})

test_that("new_filter_condition passes an existing filter_condition through", {
  finterface <- local_file_interface()
  fcondition <- new_filter_condition(rlang::quo(num < 3), finterface)
  expect_identical(new_filter_condition(fcondition, finterface), fcondition)
})

test_that("valid condition expressions all construct without error", {
  finterface <- local_summary_stats_interface()
  threshold <- 5e-8
  valid_conditions <- list(
    rlang::quo(chr == 1),
    rlang::quo(pos != 100),
    rlang::quo(5000 < pos),
    rlang::quo(pos %in% c(1, 2, 3)),
    rlang::quo(pval < threshold),
    rlang::quo(chr == 1 & pval < threshold),
    rlang::quo(chr == 1 | pos < 10),
    rlang::quo((chr == 1 | pos < 10) & pval < threshold)
  )
  for (condition in valid_conditions) {
    fcondition <- new_filter_condition(condition, finterface)
    expect_true(is.filter_condition(fcondition))
  }
})

test_that("a bare literal condition errors clearly", {
  finterface <- local_file_interface()
  expect_error(
    finterface[42],
    "Cannot build a filter_condition from"
  )
  expect_error(
    new_filter_condition(rlang::quo("foo"), finterface),
    "Cannot build a filter_condition from"
  )
})

test_that("a call that is not a condition errors clearly", {
  finterface <- local_file_interface()
  expect_error(
    new_filter_condition(rlang::quo(c(1, 2, 3)), finterface),
    "Cannot build a filter_condition from"
  )
})

test_that("a comparison referencing no file column errors clearly", {
  finterface <- local_file_interface()
  expect_error(
    new_filter_condition(rlang::quo(not_a_col == 1), finterface),
    "Cannot build a filter_condition from"
  )
})

test_that("dispatch recognizes an in_filter_condition atom over a literal field", {
  finterface <- local_summary_stats_interface()
  context <- as_fc_context(finterface, rlang::quo())
  atom <- new_filter_condition(
    rlang::new_quosure(
      rlang::call2("in_filter_condition", "$2", c("100", "200"))
    ),
    finterface = context,
    build = "b38"
  )

  compiled <- emit_non_genomic_condition(atom, finterface = finterface)
  random_code <- sub("^file", "", basename(compiled$additional_files))
  expect_equal(compiled$condition, sprintf("($2 in var%s)", random_code))
  # A literal field expression stays a membership test, never a positional
  # range: the atom records no constraint (no OR-chain extraction).
  expect_null(genomic_constraint(atom))
})

test_that("in_membership_atom builds a membership atom over a literal field", {
  finterface <- local_summary_stats_interface()
  context <- as_fc_context(finterface, rlang::quo())
  atom <- in_membership_atom("$2", c("100", "200"), context, build = "b38")

  compiled <- emit_non_genomic_condition(atom, finterface = finterface)
  random_code <- sub("^file", "", basename(compiled$additional_files))
  expect_equal(compiled$condition, sprintf("($2 in var%s)", random_code))
  expect_equal(readLines(compiled$additional_files), c("100", "200"))

  # A literal field expression must stay an awk membership test, never become a
  # positional range: the atom records no constraint (no OR-chain extraction).
  expect_null(genomic_constraint(atom))
})

test_that("combine_filter_condition drops an empty right operand", {
  expect_equal(
    combine_filter_condition(
      list(condition = "$1 == \"1\""),
      list(condition = NULL),
      "||"
    )$condition,
    "$1 == \"1\""
  )
})

test_that("combine_filter_condition drops an empty left operand", {
  expect_equal(
    combine_filter_condition(
      list(condition = NULL),
      list(condition = "$2 <= 10"),
      "&&"
    )$condition,
    "$2 <= 10"
  )
})

test_that("combine_filter_condition reduces two empty operands to NULL", {
  combined <- combine_filter_condition(
    list(condition = NULL),
    list(condition = NULL),
    "||"
  )
  expect_null(combined$condition)
  expect_equal(
    combine_filter_condition(
      list(
        condition = NULL,
        variable_arrays = "var1[$1]",
        additional_files = "f1"
      ),
      list(
        condition = NULL,
        variable_arrays = "var2[$2]",
        additional_files = "f2"
      ),
      "||"
    )[c("variable_arrays", "additional_files")],
    list(
      variable_arrays = c("var1[$1]", "var2[$2]"),
      additional_files = c("f1", "f2")
    )
  )
})

test_that("an OR of two purely positional branches runs", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  result <- finterface[
    (chr == "chr1" & 150 <= pos & pos <= 350) |
      (chr == "chr2" & 250 <= pos & pos <= 450)
  ]
  expect_equal(nrow(result), 4)
  expect_equal(result$chr, c("1", "1", "2", "2"))
  expect_equal(result$pos, c(200, 300, 300, 400))

  expect_read_matches_r(
    finterface,
    quote(
      (chr == "1" & 150 <= pos & pos <= 350) |
        (chr == "2" & 250 <= pos & pos <= 450)
    ),
    expected_awk_condition = paste0(
      '($1 == "1" || $1 == "chr1") && 150 <= $2 && $2 <= 350 || ',
      '($1 == "2" || $1 == "chr2") && 250 <= $2 && $2 <= 450'
    )
  )
  expect_read_matches_r(
    finterface,
    quote((chr == "1" | chr == "2") & (pos <= 200 | 400 <= pos)),
    expected_awk_condition = paste0(
      '(($1 == "1" || $1 == "chr1") && $2 <= 200 || ',
      '($1 == "1" || $1 == "chr1") && 400 <= $2 || ',
      '($1 == "2" || $1 == "chr2") && $2 <= 200 || ',
      '($1 == "2" || $1 == "chr2") && 400 <= $2)'
    )
  )
})

test_that("an OR of two branches keeps each branch's positions", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  result <- finterface[
    (chr == "chr1" & pos <= 200 & ref == "A") |
      (chr == "chr2" & pos <= 200 & ref == "C")
  ]
  expect_equal(nrow(result), 2)
  expect_equal(result$chr, c("1", "2"))
  expect_equal(result$pos, c(100, 200))
})

test_that("non_genomic_is_and_block is FALSE for an OR of non-genomic tests", {
  finterface <- local_summary_stats_interface()
  expect_false(
    new_filter_condition(
      rlang::quo((chr == 1 & ref == "A") | (chr == 2 & alt == "T")),
      finterface
    ) |>
      non_genomic_is_and_block()
  )
  expect_false(
    new_filter_condition(rlang::quo(ref == "A" | alt == "T"), finterface) |>
      non_genomic_is_and_block()
  )
})

test_that("non_genomic_is_and_block is TRUE when no OR reaches those tests", {
  finterface <- local_summary_stats_interface()
  expect_true(
    new_filter_condition(rlang::quo(chr == 1 & pval < .05), finterface) |>
      non_genomic_is_and_block()
  )
  expect_true(
    new_filter_condition(rlang::quo(chr == 1 | chr == 2), finterface) |>
      non_genomic_is_and_block()
  )
})

test_that("format() reports the regions a condition constrains", {
  finterface <- local_summary_stats_interface()

  expect_equal(
    format(new_filter_condition(rlang::quo(pval < 0.5), finterface)),
    "pval < 0.5"
  )
  expect_equal(
    format(new_filter_condition(
      rlang::quo(pval < 0.5 & chr == 1 & chr == 2),
      finterface
    )),
    "pval < 0.5 {}"
  )
  expect_match(
    format(new_filter_condition(
      rlang::quo(pval < 0.5 & chr == 1),
      finterface
    )),
    "{1",
    fixed = TRUE
  )
  expect_equal(
    format(new_filter_condition(
      rlang::quo((chr == 1 & pval < 0.05) | (chr == 3 & pval < 0.05)),
      finterface
    )),
    "(pval < 0.05) {1:1-} | (pval < 0.05) {3:1-}"
  )
})

test_that("a parenthesized chromosome or position test filters the read", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  expect_read_matches_r(
    finterface,
    quote((chr == "1")),
    expected_awk_condition = '($1 == "1" || $1 == "chr1")'
  )
  expect_read_matches_r(
    finterface,
    quote((chr == "1") | (pval < 0.5)),
    expected_awk_condition = '($1 == "1" || $1 == "chr1") || ($5 < 0.5)'
  )
  expect_read_matches_r(
    finterface,
    quote(ref == "A" & (pos <= 200 | 400 <= pos)),
    expected_awk_condition = paste0(
      '(uppercase_ref() && ($3 == "A")) && ',
      '($2 <= 200 || 400 <= $2)'
    )
  )
  expect_read_matches_r(
    finterface,
    quote(pval < 0.05 & (chr == "1" | chr == "2")),
    expected_awk_condition = paste0(
      '$5 < 0.05 && ',
      '(($1 == "1" || $1 == "chr1") || ($1 == "2" || $1 == "chr2"))'
    )
  )
})

test_that("an OR node records no constraint and derives the branch union", {
  finterface <- local_summary_stats_interface()
  fcondition <- new_filter_condition(
    rlang::quo(
      (chr == 1 & 123 <= pos & pos <= 50000) |
        (chr == 1 & 60000 <= pos & pos <= 99999)
    ),
    finterface,
    build = "b38"
  )
  expect_null(attr(fcondition, "genomic_constraint"))
  expect_equal(
    source_regions(fcondition),
    new_region_set(
      chr   = c(1, 1),
      start = c(123, 60000),
      end   = c(50000, 99999),
      build = "b38"
    )
  )
})

test_that("an OR of branches sharing a range has a single genomic scope", {
  finterface <- local_summary_stats_interface()
  expect_true(
    new_filter_condition(
      rlang::quo(
        chr == 1 & ref == "A" | chr == 1 & alt == "G" | chr == 1 & pval < 0.5
      ),
      finterface
    ) |>
      has_single_genomic_scope()
  )
})

test_that("an OR branch repeating its partner's constraint emits both", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  expect_read_matches_r(
    finterface,
    quote(chr == "1" | chr == "1" & pval < 0.5),
    expected_awk_condition = paste0(
      '($1 == "1" || $1 == "chr1") || ',
      '$5 < 0.5 && ($1 == "1" || $1 == "chr1")'
    )
  )
  expect_read_matches_r(
    finterface,
    quote(100 <= pos & pos <= 300 | 100 <= pos & pos <= 300 & pval < 0.5),
    expected_awk_condition =
      "100 <= $2 && $2 <= 300 || $5 < 0.5 && 100 <= $2 && $2 <= 300"
  )
})

test_that("a genomic constraint beside a parenthesized OR filters the read", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  expect_read_matches_r(
    finterface,
    quote(pos <= 200 & (ref == "A" | alt == "G")),
    expected_awk_condition = paste0(
      '(((uppercase_ref() && ($3 == "A")) || ',
      '(uppercase_alt() && ($4 == "G")))) && $2 <= 200'
    )
  )
  expect_read_matches_r(
    finterface,
    quote(chr == "1" & (ref == "A" | alt == "G")),
    expected_awk_condition = paste0(
      '(((uppercase_ref() && ($3 == "A")) || ',
      '(uppercase_alt() && ($4 == "G")))) && ($1 == "1" || $1 == "chr1")'
    )
  )
})

test_that("a region_set beside a parenthesized OR filters the read", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  regions <- new_region_set(
    chr   = 1,
    end   = 250,
    build = build(finterface)
  )
  expect_match(
    finterface[regions & (ref == "A" | alt == "G"), return_only_cmd = TRUE],
    paste0(
      'if ((((uppercase_ref() && ($3 == "A")) || ',
      '(uppercase_alt() && ($4 == "G")))) && ($1 == "1" || $1 == "chr1") && ',
      '$2 <= 250) {'
    ),
    fixed = TRUE
  )
  result <- finterface[regions & (ref == "A" | alt == "G")]
  expect_equal(result$chr, c("1", "1"))
  expect_equal(result$pos, c(100L, 200L))
})

test_that("a repeated constraint is emitted once, not at every node", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  expect_read_matches_r(
    finterface,
    quote(
      (chr == "1" & (ref == "A" | alt == "G")) &
        (chr == "1" & (pval < 0.5 | alt == "T"))
    ),
    expected_awk_condition = paste0(
      '((((uppercase_ref() && ($3 == "A")) || ',
      '(uppercase_alt() && ($4 == "G")))) && ',
      '(($5 < 0.5 || (uppercase_alt() && ($4 == "T"))))) && ',
      '($1 == "1" || $1 == "chr1")'
    )
  )
})

test_that("a repeated region_set is emitted once", {
  finterface <- local_file_interface(dt = dummy_fixed_summary_stats())
  regions <- new_region_set(
    chr   = c(1, 2),
    end   = c(250, 250),
    build = build(finterface)
  )
  expect_match(
    finterface[
      regions & (ref == "A" | alt == "G") & (pval < 0.5 | alt == "T"),
      return_only_cmd = TRUE
    ],
    paste0(
      'if ((((uppercase_ref() && ($3 == "A")) || ',
      '(uppercase_alt() && ($4 == "G"))) && ',
      '($5 < 0.5 || (uppercase_alt() && ($4 == "T")))) && ',
      '(($1 == "1" || $1 == "chr1") && $2 <= 250 || ',
      '($1 == "2" || $1 == "chr2") && $2 <= 250)) {'
    ),
    fixed = TRUE
  )
})

test_that("has_position_condition detects a constraint on either bound", {
  finterface <- local_summary_stats_interface(build = "b38")
  detects <- function(fcall) {
    has_position_condition(
      new_filter_condition(fcall, finterface, build = "b38")
    )
  }

  expect_false(detects(rlang::quo(NULL)))
  expect_false(detects(rlang::quo(ref == "A")))
  expect_false(detects(rlang::quo(pval < .05)))
  expect_false(detects(rlang::quo(chr == 1)))
  # grepl on pos cannot be enumerated into a range, so it stays non-genomic
  expect_false(detects(rlang::quo(grepl("123", pos))))

  expect_true(detects(rlang::quo(pos < 456)))
  expect_true(detects(rlang::quo(123 < pos & pos < 456 & pval < .05)))
  expect_true(detects(rlang::quo(chr == 1 & 123 < pos & pval < .05)))
  expect_true(detects(rlang::quo(chr == 1 | 123 < pos & pval < .05)))

  # Read from the constraint rather than the expression
  chr_only <- new_region_set(chr = 1, build = "b38")
  ranged <- new_region_set(chr = 1, start = 100, end = 200, build = "b38")
  expect_false(detects(rlang::quo(chr_only)))
  expect_true(detects(rlang::quo(ranged)))
})

test_that("constraint combinators treat NULL as a full region set", {
  regions <- new_region_set(chr = 1, build = "b38")

  expect_equal(and_constraints(NULL, regions), regions)
  expect_equal(and_constraints(regions, NULL), regions)
  expect_null(and_constraints(NULL, NULL))

  expect_null(or_constraints(NULL, regions))
  expect_null(or_constraints(regions, NULL))
  expect_null(or_constraints(NULL, NULL))
})

test_that("a condition that restricts nothing records no constraint", {
  finterface <- local_summary_stats_interface(build = "b38")
  fcondition <- new_filter_condition(
    rlang::quo(pval < 0.05), finterface, build = "b38"
  )

  expect_null(genomic_constraint(fcondition))
  expect_true(is_full_region_set(source_regions(fcondition)))
})

test_that(
  "is_unconstrained holds for an absent constraint and for a full region set",
  {
    expect_true(is_unconstrained(NULL))
    expect_true(is_unconstrained(full_region_set(build = "b38")))
    expect_false(is_unconstrained(new_region_set(chr = 1, build = "b38")))
  }
)

test_that("is_overconstrained holds only for an empty region set constraint", {
  expect_false(is_overconstrained(NULL))
  expect_true(is_overconstrained(empty_region_set(build = "b38")))
  expect_false(is_overconstrained(full_region_set(build = "b38")))
  expect_false(is_overconstrained(new_region_set(chr = 1, build = "b38")))
})

test_that("eq_constraints reads an absent constraint as a full region set", {
  full <- full_region_set(build = "b38")
  constrained <- new_region_set(chr = 1, build = "b38")

  expect_true(eq_constraints(NULL, NULL))
  expect_true(eq_constraints(NULL, full))
  expect_false(eq_constraints(NULL, constrained))
  expect_true(eq_constraints(full, NULL))
  expect_false(eq_constraints(constrained, NULL))
  expect_true(eq_constraints(constrained, constrained))
  expect_false(eq_constraints(constrained, full))
})

test_that("building a condition allocates no full region set", {
  finterface <- local_summary_stats_interface(build = "b38")
  allocations <- 0L
  unmocked_full_region_set <- full_region_set
  testthat::local_mocked_bindings(
    full_region_set = function(...) {
      allocations <<- allocations + 1L
      unmocked_full_region_set(...)
    }
  )

  new_filter_condition(rlang::quo(pval < 0.05), finterface, build = "b38")
  expect_equal(allocations, 0L)

  new_filter_condition(
    rlang::quo(chr == 1 & pval < 0.05), finterface, build = "b38"
  )
  expect_equal(allocations, 0L)
})

test_that("combining conditions records the constraint on one node only", {
  finterface <- local_summary_stats_interface(build = "b38")

  combined <- new_filter_condition(
    rlang::quo((chr == 1 & pval < 0.05) & (2 < chr | pos < 500)),
    finterface,
    build = "b38"
  )
  expect_null(genomic_constraint(combined[[2]]))
  expect_null(genomic_constraint(combined[[3]]))

  wrapped <- new_filter_condition(
    rlang::quo((chr == 1 & pval < 0.05)), finterface, build = "b38"
  )
  expect_null(genomic_constraint(wrapped[[2]]))

  expect_null(genomic_constraint(unconstrained_condition(build = "b38")))
})

test_that("get_used_columns names no coordinate column without one", {
  finterface <- local_summary_stats_interface(build = "b38")
  expect_equal(
    new_filter_condition(rlang::quo(pval < 0.05), finterface, build = "b38") |>
      get_used_columns(finterface),
    "pval"
  )
})

test_that("genomic_constraint errors on anything but a filter condition", {
  expect_error(
    genomic_constraint(as.symbol("chr")),
    "is.filter_condition(fcondition) is not TRUE",
    fixed = TRUE
  )
  expect_error(
    genomic_constraint(NULL),
    "is.filter_condition(fcondition) is not TRUE",
    fixed = TRUE
  )
})
