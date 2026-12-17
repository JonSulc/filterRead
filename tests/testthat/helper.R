dummy_dt <- function(
  nrows = 6,
  ...
) {
  data.table::data.table(
    char = letters[seq_len(nrows)],
    num  = seq_len(nrows)
  ) |>
    apply_formatting(...)
}

apply_formatting <- function(
  dt,
  values_are_quoted = FALSE,
  prefixes = NULL
) {
  add_prefixes_to_dt(dt, prefixes)
  add_quotes_to_dt(dt, values_are_quoted)
  invisible(dt)
}

add_prefixes_to_dt <- function(
  dt,
  prefixes
) {
  purrr::walk(
    names(prefixes),
    \(column_name) {
      dt[
        ,
        (column_name) := paste0(prefixes[[column_name]], get(column_name))
      ][]
    }
  )
  invisible(dt)
}
add_quotes_to_dt <- function(
  dt,
  values_are_quoted
) {
  if (!values_are_quoted) {
    return(dt)
  }
  dt[
    ,
    names(.SD) := lapply(.SD, add_quotes),
    .SDcols = is.character
  ][]
  data.table::setnames(
    dt,
    add_quotes(names(dt))
  )
  invisible(dt)
}

# If `x` argument of sample is length 1 integer, will sample from 1:x instead
rsample <- function(
  x,
  size,
  replace = TRUE,
  ...
) {
  if (length(x) == 1) {
    return(rep(x, size))
  }
  sample(x, size, replace = replace, ...)
}

dummy_summary_stats <- function(
  nrows = 500,
  chr = 1:22,
  start = 1,
  end = 12345,
  ref = c("A", "C", "G", "T"),
  alt = c("A", "C", "G", "T"),
  effect = NULL,
  pval = NULL,
  random_names = FALSE,
  values_are_quoted = FALSE,
  prefixes = NULL,
  encode_columns = FALSE,
  rsids = FALSE,
  alleles_as_a1_a2_alt = FALSE
) {
  if (is.null(pval)) pval <- runif(nrows)
  if (is.null(effect)) effect <- rnorm(nrows)
  dt <- data.table::data.table(
    chr = rsample(chr, nrows),
    pos = rsample(start:end, nrows, replace = FALSE),
    ref = sample(ref, nrows, replace = TRUE),
    pval = pval,
    effect = effect
  )[
    order(chr, pos)
  ]
  dt[
    ,
    alt := sample(setdiff(alt, ref), .N, replace = TRUE),
    by = ref
  ][]

  data.table::setcolorder(
    dt,
    c("chr", "pos", "ref", "alt", "effect", "pval")
  )

  add_prefixes_to_dt(dt, prefixes)

  if (isTRUE(encode_columns)) {
    dt <- encode_column(dt)
  } else if (!isFALSE(encode_columns)) {
    dt <- encode_column(dt, pattern = encode_columns)
  }

  if (alleles_as_a1_a2_alt) {
    dt <- switch_alt_ref_to_a1_a2(dt)
  }

  if (random_names) {
    set_random_names(dt)
  }

  add_quotes_to_dt(dt, values_are_quoted)

  dt
}

set_random_names <- function(dt) {
  data.table::setnames(
    dt,
    new = sapply(
      names(dt),
      \(cname) {
        if (!cname %in% summary_stats_standard_names_dt$standard_name) {
          return(cname)
        }
        summary_stats_standard_names_dt[
          cname,
          sample(input_name, 1),
          on = "standard_name"
        ]
      }
    )
  )
}

add_quotes <- function(something) {
  sprintf("\"%s\"", something)
}

local_csv_file <- function(
  filename = "data.csv",
  dt = dummy_dt(
    prefix = prefix,
    nrows = nrows
  ),
  ...,
  prefix = NULL,
  nrows = 6,
  env = parent.frame()
) {
  if (file.exists(filename)) stop("File ", filename, " already exists.")
  data.table::fwrite(dt, filename, ...)
  withr::defer(
    {
      file.remove(filename)
    },
    envir = env
  )
}

local_file_interface <- function(
  filename = "data.csv",
  ...,
  prefix = NULL,
  nrows = 6,
  env = parent.frame(),
  standard_names_dt = summary_stats_standard_names_dt,
  build = "b38"
) {
  local_csv_file(
    filename = filename,
    ...,
    prefix = prefix,
    nrows = nrows,
    env = env
  )

  if (!is.null(prefix)) {
    standard_names_dt <- standard_names_dt[
      data.table::data.table(
        input_name    = names(prefix),
        standard_name = names(prefix)
      ),
      on = c("input_name", "standard_name")
    ]
    standard_names_dt[
      ,
      possible_prefixes := .(unname(prefix[standard_name]))
    ][]
  }
  new_file_interface(
    filename,
    standard_names_dt = standard_names_dt,
    build = build
  )
}

local_summary_stats <- function(
  filename = "data.csv",
  nrows = 500,
  chr = 1:22,
  start = 1,
  end = 12345,
  ref = c("A", "C", "G", "T"),
  alt = c("A", "C", "G", "T"),
  effect = NULL,
  pval = NULL,
  random_names = FALSE,
  values_are_quoted = FALSE,
  prefixes = NULL,
  encode_columns = FALSE,
  env = parent.frame(),
  rsids = FALSE,
  alleles_as_a1_a2_alt = FALSE
) {
  dummy_summary_stats(
    nrows = nrows,
    chr = chr,
    start = start,
    end = end,
    ref = ref,
    alt = alt,
    effect = effect,
    pval = pval,
    random_names = random_names,
    values_are_quoted = FALSE,
    prefixes = prefixes,
    encode_columns = encode_columns,
    rsids = rsids,
    alleles_as_a1_a2_alt = alleles_as_a1_a2_alt
  ) |>
    local_csv_file(
      filename = filename,
      dt = _,
      quote = values_are_quoted,
      env = env
    )
}

local_summary_stats_interface <- function(
  filename = "data.csv",
  prefixes = NULL,
  build = NULL,
  ...,
  env = parent.frame()
) {
  local_summary_stats(filename = filename, prefixes = prefixes, ..., env = env)
  new_file_interface(filename, build = build)
}

# A file with a valid header and no records.
local_header_only_interface <- function(
  filename = "empty.csv",
  build = "b38",
  standard_names_dt = summary_stats_standard_names_dt,
  ...,
  env = parent.frame()
) {
  dummy_summary_stats(nrows = 1, ...)[0] |>
    local_csv_file(
      filename = filename,
      dt = _,
      env = env
    )
  new_file_interface(
    filename,
    standard_names_dt = standard_names_dt,
    build = build
  )
}

encode_column <- function(
  summary_stats,
  pattern = summary_stats_standard_names_dt[
    !sapply(delimiter, is.na)
  ][
    sample(.N, 1)
  ],
  drop_columns = pattern$decoded_names[[1]]
) {
  if (
    pattern[, "build" %in% decoded_names[[1]]] &
      !"build" %in% names(summary_stats)) {
    summary_stats <- summary_stats[, c(.(build = "b37"), .SD)]
    drop_columns <- c(drop_columns, "build")
  }
  if (pattern[, "allele1" %in% decoded_names[[1]]]) {
    # The pair sits beside the effect allele, as in MetaBrain
    summary_stats <- summary_stats[, c(.(allele1 = ref, allele2 = alt), .SD)]
    drop_columns <- c(drop_columns, "ref")
  }

  summary_stats[
    ,
    .(do.call(
      sprintf,
      list(pattern$pattern) |>
        c(mget(pattern$decoded_names[[1]]))
    )) |>
      setNames(pattern$input_name) |>
      c(.SD),
    .SDcols = -drop_columns
  ]
}

dummy_rsid_summary_stats <- function(
  nrows = 500,
  # Default arguments provide 1473 SNPs
  chr = 1,
  start = 123,
  end = 1234567,
  columns_to_drop = c("chr", "pos"),
  random_names = FALSE,
  build = c("b37", "b38"),
  ...
) {
  build <- match.arg(build)
  rsids <- get_tabix_process_substitution(
    chr = chr,
    start = start,
    end = end,
    dbsnp_filename = get_dbsnp_filename(build = build, full_path = TRUE)
  ) |>
    sub("^<[(](.*)[)]$", "\\1", x = _) |>
    data.table::fread(cmd = _, select = 3, col.names = "rsid")
  while (nrow(rsids) < nrows) rsids <- rbind(rsids, rsids)

  dt <- dummy_summary_stats(nrows = nrows, random_names = FALSE, ...)[
    ,
    .(rsid = rsids[seq_len(nrows), rsid]) |>
      c(.SD)
  ]

  if (!is.null(columns_to_drop)) {
    dt <- dt[
      ,
      .SD,
      .SDcols = -columns_to_drop
    ]
  }

  if (random_names) {
    set_random_names(dt)
  }

  dt
}

local_rsid_summary_stats <- function(
  filename = "data.csv",
  values_are_quoted = FALSE,
  ...,
  env = parent.frame()
) {
  dummy_rsid_summary_stats(
    ...
  ) |>
    local_csv_file(
      filename = filename,
      dt = _,
      quote = values_are_quoted,
      env = env
    )
}

local_rsid_summary_stats_interface <- function(
  filename = "data.csv",
  build = NULL,
  ...,
  env = parent.frame()
) {
  local_rsid_summary_stats(filename = filename, ..., env = env)
  new_file_interface(filename, build = build)
}

local_file_with_comments <- function(
  filename,
  comment_lines = c("##comment1", "##comment2"),
  header_prefix = "#",
  content_dt = dummy_dt(),
  sep = "\t",
  env = parent.frame()
) {
  header <- paste0(header_prefix, paste(names(content_dt), collapse = sep))
  data_lines <- apply(content_dt, 1, paste, collapse = sep)

  uncompressed <- sub("[.]gz$", "", filename)
  writeLines(c(comment_lines, header, data_lines), uncompressed)

  if (grepl("[.]gz$", filename)) {
    R.utils::gzip(uncompressed, overwrite = TRUE)
  }

  withr::defer(file.remove(filename), envir = env)
}

switch_alt_ref_to_a1_a2 <- function(summary_stats) {
  is_alt_allele1 <- sample(c(TRUE, FALSE), nrow(summary_stats), replace = TRUE)

  summary_stats[, allele1 := data.table::fifelse(is_alt_allele1, alt, ref)]
  summary_stats[, allele2 := data.table::fifelse(is_alt_allele1, ref, alt)]

  summary_stats[, ref := NULL][]

  summary_stats
}

# A synthetic single-block forward-strand chain covering chr1:lo-hi that
# shifts positions by `-offset` (the convention liftover.data.table applies:
# new = old - offset). Injected via
# local_mocked_bindings(get_shared_chain = ...).
make_fwd_chain <- function(lo, hi, offset, from, to) {
  ch <- data.table::data.table(
    start = lo, end = hi, width = hi - lo + 1L,
    chr = "1", offset = offset, new_chr = "1", rev = FALSE
  )
  data.table::setkey(ch, chr, start, end)
  data.table::setattr(ch, "from", from)
  data.table::setattr(ch, "to", to)
  ch
}

# Used to test %in% conditions
test_in_fc <- function(
  fcall,
  finterface,
  expected_condition,
  file_contents
) {
  awk_condition_list <- new_filter_condition(
    fcall,
    finterface = finterface
  ) |>
    emit_non_genomic_condition(finterface = finterface)
  expect_true(
    file.exists(awk_condition_list$additional_files)
  )
  expect_equal(
    readLines(awk_condition_list$additional_files),
    file_contents
  )
  filepath <- awk_condition_list$additional_files
  random_code <- sub(
    "^file",
    "",
    basename(awk_condition_list$additional_files)
  )
  expect_equal(
    awk_condition_list$condition,
    sprintf(
      expected_condition,
      random_code
    )
  )
  expect_equal(
    awk_condition_list$variable_arrays,
    paste0(
      "if (FILENAME == \"%s\") {\n",
      "  var%s[$0] = 1\n",
      "  next\n",
      "}"
    ) |>
      sprintf(filepath, random_code)
  )
}

# An eight-record fixture whose chromosome, position, allele and p-value
# columns each select a different subset, so a constraint dropped from the
# emitted awk changes the record set rather than passing unnoticed.
dummy_fixed_summary_stats <- function() {
  data.table::data.table(
    chr  = rep(c("chr1", "chr2"), each = 4),
    pos  = rep(c(100L, 200L, 300L, 400L), times = 2),
    ref  = rep(c("A", "C"), times = 4),
    alt  = c("T", "G", "T", "G", "T", "T", "G", "G"),
    pval = c(0.01, 0.01, 0.01, 0.9, 0.9, 0.9, 0.01, 0.9)
  )
}

# Reads `fcall` through awk and evaluates the same expression in R over the
# records the interface returns unfiltered, so the two sides differ only in
# the records the condition selects. Both are compared as sets of chr:pos
# keys. Deriving the expected records from the interface keeps column
# formatting out of the comparison, which the tests in test-chr_prefix.R cover
# instead.
expect_read_matches_r <- function(
  finterface,
  fcall,
  expected_awk_condition = NULL
) {
  if (!is.null(expected_awk_condition)) {
    testthat::expect_match(
      eval(bquote(finterface[.(fcall), return_only_cmd = TRUE])),
      paste0("if (", expected_awk_condition, ") {"),
      fixed = TRUE
    )
  }
  read <- eval(bquote(finterface[.(fcall)]))
  expected <- finterface[][eval(fcall)]
  testthat::expect_equal(
    sort(paste0(read$chr, ":", read$pos)),
    sort(paste0(expected$chr, ":", expected$pos)),
    info = paste(deparse(fcall), collapse = "")
  )
}

# Summary statistics whose chromosome and position reach a read only through
# MarkerName's `%s:%s:SNP` encoding, spelled as the `chr` argument supplies
# them.
make_decoded_chr_stats <- function(chr = "chr1") {
  data.table::data.table(
    MarkerName = sprintf("%s:%i:SNP", chr, c(1000000L, 2000000L)),
    ref = c("A", "C"),
    alt = c("G", "T"),
    pval = c(0.01, 0.9)
  )
}

# Summary statistics whose alleles reach a read only as an SNPAlleles pair
# beside the effect allele, so ref is derived from the pair.
make_effect_allele_pair_stats <- function() {
  data.table::data.table(
    chr = "1",
    pos = c(1L, 2L),
    SNPAlleles = c("A/G", "C/T"),
    SNPEffectAllele = c("G", "C"),
    pval = c(0.1, 0.2)
  )
}

# A configuration in a temporary directory, so a test that writes one does not
# open the caller's own. Clears what get_awk() reads on the way in, the loaded
# configuration and the session's awk executable, and restores both on the way
# out, so the reads that follow neither see the test's configuration nor probe
# the awk executable again.
local_config <- function(.local_envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = .local_envir)
  withr::local_envvar(
    R_USER_CONFIG_DIR = dir,
    .local_envir = .local_envir
  )
  found <- mget(
    c("config_data", "config_loaded", "awk"),
    envir = .filterread_env,
    ifnotfound = list(NULL)
  )
  .filterread_env$config_loaded <- FALSE
  .filterread_env$awk <- NULL
  withr::defer(list2env(found, envir = .filterread_env), envir = .local_envir)
  dir
}

# A symlink to the machine's awk inside a new directory of a temporary
# directory, so a test can name an awk executable whose path the shell must
# have quoted, or one it can remove.
local_awk_symlink <- function(dir_name, .local_envir = parent.frame()) {
  dir <- file.path(withr::local_tempdir(.local_envir = .local_envir), dir_name)
  dir.create(dir)
  executable <- file.path(dir, "awk")
  file.symlink(Sys.which("awk"), executable)
  executable
}

# The executable a constructed command names. Mocking the resolver keeps a
# test that pins a command string independent of what the machine carries and
# of what is configured. A read the test performs runs under it too, so a
# value no executable answers to is set after any fixture that reads.
local_awk <- function(
  executable = "awk",
  .local_envir = parent.frame()
) {
  testthat::local_mocked_bindings(
    get_awk = function() executable,
    .env = .local_envir
  )
}
