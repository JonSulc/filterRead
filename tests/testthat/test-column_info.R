test_that("read_fields joins each field to the standard names it maps to", {
  local_summary_stats()
  finterface <- structure(
    list(
      filename = "data.csv",
      gzipped = FALSE,
      sep = ","
    ),
    class = c("file_interface", "list")
  )
  expect_equal(
    read_fields(finterface)[
      ,
      .SD,
      .SDcols = -"input_name"
    ],
    data.table::data.table(
      standard_name     = c("chr", "pos", "ref", "alt", "effect", "pval"),
      possible_prefixes = c(list("chr"), rep(list(NULL), 5)),
      class             = c("character", rep(NA_character_, 5)),
      pattern           = NA_character_,
      regex             = NA_character_,
      decoded_names     = list(),
      delimiter         = NA_character_,
      field_index       = 1:6
    )
  )
})

test_that("filter_regex_matches keeps the encoding every value matches", {
  local_summary_stats(encode_columns = TRUE)
  finterface <- structure(
    list(
      filename = "data.csv",
      gzipped = FALSE,
      sep = ","
    ),
    class = c("file_interface", "list")
  )
  fields <- read_fields(finterface)
  data_to_check <- head(finterface, 500)

  fields <- filter_regex_matches(fields, data_to_check)

  expect_true(
    all(grepl(fields$regex[1], data_to_check[[1]]))
  )
})

test_that("Unquoted column detection works", {
  local_summary_stats(values_are_quoted = FALSE, random_names = FALSE)
  finterface <- structure(
    list(
      filename = "data.csv",
      gzipped = FALSE,
      sep = ","
    ),
    class = c("file_interface", "list")
  )
  expect_equal(
    are_values_quoted(finterface),
    c(
      chr = FALSE, pos = FALSE, ref = FALSE, alt = FALSE,
      effect = FALSE, pval = FALSE
    )
  )
})
test_that("Quoted column detection works", {
  local_summary_stats(values_are_quoted = TRUE, random_names = FALSE)
  finterface <- structure(
    list(
      filename = "data.csv",
      gzipped = FALSE,
      sep = ","
    ),
    class = c("file_interface", "list")
  )
  expect_equal(
    are_values_quoted(finterface),
    c(
      chr = FALSE, pos = FALSE, ref = TRUE, alt = TRUE,
      effect = FALSE, pval = FALSE
    )
  )
})

test_that("a column is quoted where every value it carries is", {
  local_csv_file(
    filename = "sparse.csv",
    dt = data.table::data.table(
      chr_colon_pos = c(NA_character_, "2:200"),
      pval = c(0.01, 0.2)
    ),
    quote = TRUE
  )
  finterface <- structure(
    list(filename = "sparse.csv", gzipped = FALSE, sep = ","),
    class = c("file_interface", "list")
  )
  expect_equal(
    are_values_quoted(finterface),
    c(chr_colon_pos = TRUE, pval = FALSE)
  )
})

test_that("resolve_dropped_prefix separates a carried prefix from none", {
  summary_stats <- dummy_summary_stats()
  expect_equal(
    resolve_dropped_prefix(
      prefixes = "chr",
      values = as.character(summary_stats$chr),
      column = "chr",
      allow_inconsistent = TRUE
    ),
    NA_character_
  )

  summary_stats <- dummy_summary_stats(prefixes = list(chr = "chr"))
  expect_equal(
    resolve_dropped_prefix(
      prefixes = "chr",
      values = summary_stats$chr,
      column = "chr",
      allow_inconsistent = TRUE
    ),
    "chr"
  )
})

test_that("resolve_dropped_prefix finds the prefix beside a scaffold name", {
  expect_equal(
    resolve_dropped_prefix(
      prefixes = "chr",
      values = c("chr10", "GL000209.1"),
      column = "chr",
      allow_inconsistent = TRUE
    ),
    "chr"
  )
  expect_equal(
    resolve_dropped_prefix(
      prefixes = "chr",
      values = c("GL000209.1", "KI270220.1"),
      column = "chr",
      allow_inconsistent = TRUE
    ),
    NA_character_
  )
})

test_that("a declared prefix is dropped whatever else the declaration holds", {
  finterface <- local_file_interface(prefix = list(char = "test"))
  expect_equal(finterface$column_info[name == "char", dropped_prefix], "test")
  expect_equal(finterface[]$char, letters[1:6])
})

test_that("Encoded columns are detected", {
  local_summary_stats()
  finterface <- structure(
    list(
      filename = "data.csv",
      gzipped = FALSE,
      sep = ","
    ),
    class = c("file_interface", "list")
  )
  fields <- read_fields(finterface)
  expect_equal(
    resolve_column_origins(fields)$column_origin,
    rep("field", 6)
  )
  suppressMessages(withr::deferred_run())

  patterns <- summary_stats_standard_names_dt[!sapply(delimiter, is.na)]

  for (index in seq_len(nrow(patterns))) {
    pattern <- patterns[index]
    filename <- sprintf("encoded_%d.csv", index)
    local_summary_stats(filename, encode_columns = pattern)
    finterface <- structure(
      list(
        filename = filename,
        gzipped = FALSE,
        sep = ","
      ),
      class = c("file_interface", "list")
    )
    fields <- read_fields(finterface)
    data_to_check <- head(finterface, 500)
    fields <- filter_regex_matches(fields, data_to_check)

    add_quoted_column(fields, finterface)

    expect_equal(
      resolve_column_origins(fields)[
        column_origin == "decoded",
        .(name, encoded_column, decoded_position)
      ],
      data.table::data.table(
        name = pattern$decoded_names[[1]],
        encoded_column = pattern$input_name,
        decoded_position = seq_along(pattern$decoded_names[[1]])
      )
    )
  }
})

test_that("a derived allele takes whichever allele the known one is not", {
  finterface <- local_file_interface(
    dt = data.table::data.table(
      chr = "1",
      pos = c(1L, 2L),
      allele1 = c("A", "C"),
      allele2 = c("G", "T"),
      EA = c("G", "C"),
      pval = c(0.1, 0.2)
    )
  )
  expect_equal(
    resolve_materialization_steps(finterface$column_info)[action == "derive"] |>
      emit_step(column_info = finterface$column_info),
    "if ($3 == $5) {
  nea = $4
} else {
  nea = $3
}"
  )
})

test_that("the derive step unquotes only inputs whose quoting differs", {
  quoted_fields <- local_file_interface(
    filename = "quoted_fields.csv",
    dt = data.table::data.table(
      chr = "1",
      pos = c(1L, 2L),
      allele1 = c("A", "C"),
      allele2 = c("G", "T"),
      alt = c("G", "C")
    ),
    quote = TRUE
  )
  expect_equal(
    resolve_materialization_steps(quoted_fields$column_info)[
      action == "derive"
    ] |>
      emit_step(column_info = quoted_fields$column_info),
    "if ($3 == $5) {
  nea = $4
} else {
  nea = $3
}"
  )

  quoted_pair <- local_file_interface(
    filename = "quoted_pair.csv",
    dt = data.table::data.table(
      chr = "1",
      pos = c(1L, 2L),
      SNPAlleles = c("A/G", "C/T"),
      SNPEffectAllele = c("G", "C")
    ),
    quote = TRUE
  )
  expect_equal(
    resolve_materialization_steps(quoted_pair$column_info)[
      action == "derive"
    ] |>
      emit_step(column_info = quoted_pair$column_info),
    "if (encoded1[2] == substr($4, 2, length($4) - 2)) {
  nea = encoded1[3]
} else {
  nea = encoded1[2]
}"
  )
})

test_that("allele1, allele2 and alt derive a ref read after alt", {
  local_summary_stats(alleles_as_a1_a2_alt = TRUE)
  finterface <- new_file_interface("data.csv") |>
    suppressMessages() |>
    withr::with_output_sink(new = "/dev/null")
  expect_equal(
    column_names(finterface),
    c("chr", "pos", "alt", "ref", "effect", "pval", "allele1", "allele2")
  )
  expect_equal(
    head(finterface) |>
      colnames(),
    c("chr", "pos", "alt", "ref", "effect", "pval", "allele1", "allele2")
  )
})

test_that("An encoded column with no records to verify is left packed", {
  patterns <- summary_stats_standard_names_dt[!sapply(delimiter, is.na)]

  for (index in seq_len(nrow(patterns))) {
    pattern <- patterns[index]
    finterface <- local_header_only_interface(
      sprintf("encoded_empty_%d.csv", index),
      encode_columns = pattern
    )
    result <- read_file_interface(finterface)

    expect_false(any(pattern$decoded_names[[1]] %in% column_names(finterface)))
    expect_true(pattern$input_name %in% column_names(finterface))
    expect_equal(names(result), column_names(finterface))
    expect_equal(nrow(result), 0L)
  }
})

test_that("an encoded column decodes with or without an optional suffix", {
  local_csv_file(
    dt = data.table::data.table(
      Chr_Pos = c("1:12345", "X:34567:ID"),
      pval = c(0.1, 0.2)
    )
  )
  finterface <- new_file_interface("data.csv") |>
    suppressMessages()
  expect_equal(finterface[]$chr, c("1", "X"))
  expect_equal(finterface[]$pos, c(12345L, 34567L))
})

test_that("resolve_column_values splits an encoded column on its delimiter", {
  data_to_check <- data.table::data.table(
    MarkerName = c("b37-c1:1000-123", "b37-c2:2000-456")
  )
  column_info <- data.table::data.table(
    name = c("MarkerName", "chr"),
    column_origin = c("field", "decoded"),
    input_name = c("MarkerName", NA),
    delimiter = c("-c|:|-", NA),
    encoded_column = c(NA, "MarkerName"),
    decoded_position = c(NA, 2L)
  )
  expect_equal(
    resolve_column_values("chr", column_info, data_to_check),
    c("1", "2")
  )
  expect_equal(
    resolve_column_values("MarkerName", column_info, data_to_check),
    c("b37-c1:1000-123", "b37-c2:2000-456")
  )
})

test_that("a decoded column takes the metadata its standard name declares", {
  finterface <- local_file_interface(
    dt = make_decoded_chr_stats(), build = "b38"
  )
  expect_equal(
    finterface$column_info[name == "chr", possible_prefixes],
    list("chr")
  )
  expect_equal(
    finterface$column_info[name == "chr", class],
    "character"
  )
  expect_true(is.na(finterface$column_info[name == "pos", dropped_prefix]))
})

test_that("a caller's standard_names_dt governs a decoded column", {
  standard_names_dt <- data.table::copy(summary_stats_standard_names_dt)
  standard_names_dt[
    standard_name == "chr",
    possible_prefixes := .(.(c("ch", "Ch")))
  ][]

  finterface <- local_file_interface(
    dt = make_decoded_chr_stats(chr = "ch1"),
    build = "b38",
    standard_names_dt = standard_names_dt
  )
  expect_equal(
    finterface$column_info[name == "chr", possible_prefixes],
    list(c("ch", "Ch"))
  )
  expect_equal(finterface$column_info[name == "chr", dropped_prefix], "ch")
})

test_that(
  "a build-encoded parent yields a bare chr and an undeclared build",
  {
    finterface <- local_file_interface(
      dt = data.table::data.table(
        MarkerName = c("b37-c1:1000-123", "b37-c2:2000-456"),
        pval = c(0.1, 0.2)
      ),
      build = "b37"
    )
    expect_true(is.na(finterface$column_info[name == "chr", dropped_prefix]))
    expect_equal(
      finterface$column_info[name == "build", possible_prefixes], list(NULL)
    )
    expect_identical(finterface[]$chr, c("1", "2"))
    expect_identical(finterface[]$build, c("b37", "b37"))
  }
)

test_that("validate_column_info errors on a decoded column of no encoded one", {
  column_info <- data.table::data.table(
    name = c("chr", "pos"),
    column_origin = "decoded",
    array = NA_character_,
    encoded_column = "chr_colon_pos"
  )
  expect_error(
    validate_column_info(column_info),
    "Got: chr, pos from chr_colon_pos",
    fixed = TRUE
  )
})

test_that("validate_column_info errors on two columns sharing an array", {
  column_info <- data.table::data.table(
    name = c("MarkerName", "SNPAlleles"),
    column_origin = "field",
    array = "encoded1",
    encoded_column = NA_character_
  )
  expect_error(
    validate_column_info(column_info),
    "Got: MarkerName, SNPAlleles into encoded1",
    fixed = TRUE
  )
})

test_that("validate_column_info errors on a name on two columns", {
  column_info <- data.table::data.table(
    name = c("alt", "alt", "N", "N"),
    column_origin = "field",
    array = NA_character_,
    encoded_column = NA_character_
  )
  expect_error(
    validate_column_info(column_info),
    "Repeated: alt, N",
    fixed = TRUE
  )
})
