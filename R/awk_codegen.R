# =============================================================================
# Awk Command Assembly
# =============================================================================
# These functions assemble the final awk command from components: BEGIN block,
# condition blocks, file handling, etc.

#' Check if this is a simple read with no filtering/processing
#'
#' @param branches Branch data.table from fcondition_and_rsid_to_awk (or NULL)
#' @param array_loads Array-load data.table (may have zero rows)
#' @param column_arrays_before_conditions Awk code for pre-condition splits
#' @param column_arrays_after_conditions Awk code for post-condition processing
#' @return TRUE if no filtering needed, FALSE otherwise
#' @keywords internal
is_simple_read <- function(
  branches,
  array_loads,
  column_arrays_before_conditions,
  column_arrays_after_conditions
) {
  if (is.null(branches) &&
    is.null(column_arrays_before_conditions) &&
    is.null(column_arrays_after_conditions)) {
    return(TRUE)
  }
  is.null(branches$condition) &&
    (is.null(array_loads) || nrow(array_loads) == 0L) &&
    is.null(column_arrays_before_conditions) &&
    is.null(column_arrays_after_conditions) &&
    is.null(branches$awk_code_block)
}

#' Build awk file arguments string
#'
#' Assembles file arguments: process substitutions (tabix), array-load temp
#' files (\%in\% arrays), and main data file with appropriate separators.
#'
#' @param finterface File interface
#' @param branches Branch data.table with process_substitution
#' @param array_loads Array-load data.table with temp_file
#' @param use_command_line_fs Whether to set FS on command line
#' @return File arguments string for awk command
#' @keywords internal
build_awk_file_args <- function(
  finterface,
  branches,
  array_loads,
  use_command_line_fs
) {
  c(
    # Process substitutions (tabix queries) with tab separator
    if (!is.null(branches$process_substitution)) {
      paste(
        "FS=\"\\t\"",
        paste(branches$process_substitution, collapse = " ")
      )
    },
    # Additional temp files (%in% value arrays)
    shQuote(array_loads$temp_file, type = "sh"),
    # Reset FS to file's separator before reading main file
    if (use_command_line_fs) {
      sprintf("FS=\"%s\"", finterface$sep)
    },
    wrap_filename(finterface)
  ) |>
    paste(collapse = " ")
}

#' Compile complete awk command from components
#'
#' Assembles all awk components (BEGIN block, conditions, column processing)
#' into a runnable command. Handles both simple reads and complex filtered
#' queries with RSID matching.
#'
#' @param finterface File interface with filename, separator, prefixes
#' @param fcondition_awk Named list from fcondition_and_rsid_to_awk with two
#'   data.tables: branches (one row per condition branch) and array_loads
#'   (one row per `\%in\%` membership array)
#' @param column_arrays_before_conditions Awk code for column splits needed
#'   before evaluating conditions
#' @param column_arrays_after_conditions Awk code for column processing after
#'   condition passes (for output formatting)
#' @param nlines Optional limit on number of output lines
#' @param skip_header If TRUE and multi-file, add FNR == 1 skip inside block
#' @param use_progfile Whether to pass the program in a progfile rather than
#'   inline.
#'
#' @return Character string with complete awk command
#' @keywords internal
compile_awk_cmd <- function(
  finterface,
  fcondition_awk = NULL,
  column_arrays_before_conditions = NULL,
  column_arrays_after_conditions = get_awk_column_arrays(finterface)$after_if,
  nlines = NULL,
  skip_header = TRUE,
  use_progfile = TRUE
) {
  branches <- fcondition_awk$branches
  array_loads <- fcondition_awk$array_loads
  if (is.null(array_loads)) {
    array_loads <- data.table::data.table(
      array_load_code = character(),
      temp_file = character()
    )
  }

  # Simple read: just cat/zcat the file (with optional prefix handling)
  if (is_simple_read(
    branches,
    array_loads,
    column_arrays_before_conditions,
    column_arrays_after_conditions
  )) {
    return(
      resolve_read_cmd(
        finterface,
        nlines = nlines,
        skip_header = skip_header
      )
    )
  }

  # Detect multi-file processing (%in% with additional files, RSID matching)
  is_multi_file <- nrow(array_loads) != 0L ||
    !is.null(branches$process_substitution)

  # Build main processing code (conditions, column transforms, output)
  main_file_code <- wrap_main_file_code(
    finterface                      = finterface,
    branches                        = branches,
    column_arrays_before_conditions = column_arrays_before_conditions,
    column_arrays_after_conditions  = column_arrays_after_conditions,
    nlines                          = nlines,
    skip_header                     = skip_header && is_multi_file,
    multi_file                      = is_multi_file
  )

  # Wrap with RSID loading blocks if needed
  full_code_block <- wrap_full_code_block(
    branches,
    array_loads,
    main_file_code = main_file_code
  )

  # Determine if we need command-line FS
  # (when reading multiple files with different separators, e.g., tabix + tsv)
  use_command_line_fs <- !is.null(branches$process_substitution)

  # For multi-file, header skip is handled inside wrap_main_file_code
  emit_header_skip <- skip_header && !is_multi_file

  awk_program <- paste(
    c(
      build_awk_begin_block(
        finterface$sep,
        nlines,
        skip_header = emit_header_skip,
        use_command_line_fs = use_command_line_fs
      ),
      build_comment_filter_pattern(finterface$comment_prefix),
      if (emit_header_skip) build_header_skip_pattern(),
      full_code_block
    ),
    collapse = "\n"
  )

  if (use_progfile) {
    progfile <- tempfile(fileext = ".awk")
    writeLines(paste0(awk_program, "\n"), progfile)
    program_args <- sprintf("-f %s", shQuote(progfile, type = "sh"))
  } else {
    progfile <- NULL
    program_args <- sprintf("'%s'", awk_program)
  }

  awk_file_args <- build_awk_file_args(
    finterface,
    branches,
    array_loads,
    use_command_line_fs
  )
  cmd <- paste(get_awk(), program_args, awk_file_args)
  attr(cmd, "additional_files") <- progfile
  cmd
}

# =============================================================================
# Awk Code Block Helpers
# =============================================================================
# These functions format and structure awk code blocks.

#' Wrap code in awk block syntax \{ ... \}
#'
#' @param code Awk code string to wrap
#' @return Code wrapped in braces with proper indentation
#' @keywords internal
as_block <- function(
  code
) {
  paste0(
    "{\n",
    "  %s\n",
    "}"
  ) |>
    sprintf(increase_indent(code))
}

#' Build awk conditional output block
#'
#' Generates awk code that: (1) checks conditions, (2) processes columns,
#' (3) prints output. Handles optional RSID conditions, line limits, and
#' output prefixes.
#'
#' @param condition Awk condition string (e.g., "$5 < 5e-8")
#' @param column_arrays_after_conditions Awk code for post-condition
#'   column processing
#' @param print_prefix Optional prefix to add to output (for RSID chr:pos)
#' @param rsid_condition Optional RSID membership condition
#' @param nlines Optional output line limit
#' @param ... Additional ignored parameters
#'
#' @return Awk code block with nested conditionals
#' @keywords internal
wrap_condition_block <- function(
  condition = NULL,
  column_arrays_after_conditions = NULL,
  print_prefix = NULL,
  rsid_condition = NULL,
  nlines = NULL,
  ...
) {
  # Build print statement with optional prefix
  print_line <- sprintf(
    "print %s$0",
    ifelse(is.null(print_prefix),
      "",
      print_prefix
    )
  )

  # Add line limit check if needed
  if (length(nlines) != 0) {
    print_line <- sprintf(
      "if (++output_lines <= max_lines) %s; else exit",
      print_line
    )
  }

  # RSID condition wrapper (outer layer)
  if (is.null(rsid_condition)) {
    condition_block <- "%s"
  } else {
    condition_block <- "if (%s) {
  %%s
}" |>
      sprintf(rsid_condition)
  }

  # Regular condition wrapper (inner layer)
  if (is.null(condition)) {
    inner_block <- c(column_arrays_after_conditions, print_line) |>
      paste(collapse = "\n")
  } else {
    inner_block <- sprintf(
      "if (%s) {
  %s
}",
      condition,
      c(column_arrays_after_conditions, print_line) |>
        paste(collapse = "\n") |>
        increase_indent()
    )
  }

  # Combine blocks with proper indentation
  sprintf(
    condition_block,
    ifelse(is.null(rsid_condition),
      inner_block,
      increase_indent(inner_block)
    )
  )
}

#' Add indentation to multiline code
#' 
#' This simply increases the indent of all new lines in the code (not the first
#' line). This helps readability when checking the awk code.
#'
#' @param code Awk code string (may contain newlines)
#' @return Code with each line indented by 2 spaces
#' @keywords internal
increase_indent <- function(
  code
) {
  gsub("\n", "\n  ", code)
}

#' Build awk code for main file processing
#'
#' Assembles awk code for processing the main data file: prefix trimming,
#' column array setup, and condition blocks. For multi-file processing
#' (RSID matching), wraps code in a block with else chains.
#'
#' @param finterface File interface with trim_prefix, etc.
#' @param branches data.table with condition info per block
#' @param column_arrays_before_conditions Column splits before conditions
#' @param column_arrays_after_conditions Column processing after conditions
#' @param nlines Optional output line limit
#' @param skip_header If TRUE and multi-file, add FNR == 1 skip inside block
#' @param multi_file If TRUE, wrap the body in an awk block for the else chain
#'
#' @return Awk code string for main file processing
#' @keywords internal
wrap_main_file_code <- function(
  finterface,
  branches,
  column_arrays_before_conditions,
  column_arrays_after_conditions,
  nlines = NULL,
  skip_header = FALSE,
  multi_file = FALSE
) {
  # Build condition block(s) based on branches rows
  if (is.null(branches) || nrow(branches) == 0L) {
    condition_block <- wrap_condition_block(
      column_arrays_after_conditions = column_arrays_after_conditions,
      nlines = nlines
    )
  } else {
    # Multiple condition blocks (e.g., from OR of region sets)
    # Each row becomes an else-if branch
    condition_block <- branches[
      ,
      do.call(
        wrap_condition_block,
        c(
          .SD,
          .(
            column_arrays_after_conditions = column_arrays_after_conditions,
            nlines = nlines
          )
        )
      ),
      by = seq_len(nrow(branches))
    ]$V1 |>
      paste(collapse = "\nelse ")
  }

  # Add trim prefix processing (remove line prefixes like "chr")
  trim_prefix_code <- build_trim_prefix_code(finterface$trim_prefix)

  # For multi-file processing, skip header using FNR == 1 (resets per file)
  header_skip_code <- if (skip_header) "if (FNR == 1) next" else NULL

  # Combine: header skip -> prefix trim -> column splits -> condition blocks
  full_code <- c(
    header_skip_code, trim_prefix_code, column_arrays_before_conditions,
    condition_block
  ) |>
    paste(collapse = "\n  ")

  # Wrap in block if multi-file processing (for else chain with RSID blocks)
  if (!multi_file) {
    return(full_code)
  }

  as_block(full_code)
}

#' Combine all awk code blocks into final structure
#'
#' Assembles RSID loading blocks, array-load blocks, and main file processing
#' into a single awk code block with else chain.
#'
#' @param branches data.table with awk_code_block (RSID loaders)
#' @param array_loads data.table with array_load_code (\%in\% loaders)
#' @param main_file_code Awk code for main file processing
#'
#' @return Complete awk code block wrapped in \{ \}
#' @keywords internal
wrap_full_code_block <- function(
  branches,
  array_loads,
  main_file_code
) {
  # Order: RSID blocks -> array loads -> main file code
  # Connected with "else" for multi-file processing
  dispatch <- c(
    branches$awk_code_block,
    array_loads$array_load_code,
    main_file_code
  ) |>
    paste(collapse = "\nelse ")

  # RSID blocks dispatch on file_idx, which is incremented at each file's
  # first line so the right rsid array is populated regardless of how many
  # records each tabix process substitution returns.
  if (length(branches$awk_code_block) != 0L) {
    dispatch <- paste0("if (FNR == 1) file_idx++\n", dispatch)
  }
  as_block(dispatch)
}


# =============================================================================
# Primitive Builders (No Dependencies)
# =============================================================================
# These functions generate individual awk code fragments for specific tasks.
# They have no dependencies on other awk.R functions.

#' Escape the delimiter of an awk regex literal
#'
#' Awk regexes are extended regular expressions, so `pattern` reaches awk with
#' its metacharacters intact. Only `/`, which closes an awk regex literal, is
#' escaped.
#'
#' @param pattern Extended regex to escape
#' @return Pattern safe to place between the `/` of an awk regex literal, or
#'   NULL if input is NULL
#' @keywords internal
escape_awk_regex_delimiter <- function(pattern) {
  if (is.null(pattern)) {
    return(NULL)
  }
  gsub("/", "\\/", pattern, fixed = TRUE)
}

#' Build shell command to read file (cat or zcat)
#'
#' @param finterface File interface with filename and gzipped flag
#' @return Shell command string: "cat file" or "zcat file.gz"
#' @keywords internal
build_file_read_cmd <- function(finterface) {
  if (finterface$gzipped) {
    sprintf("zcat %s", shQuote(finterface$filename, type = "sh"))
  } else {
    sprintf("cat %s", shQuote(finterface$filename, type = "sh"))
  }
}

#' Build awk pattern to skip comment lines
#'
#' @param comment_prefix Anchored extended regex matching comment lines
#'   (e.g., "^#")
#' @return Awk pattern like \code{/^#/ \{ next \}}, or NULL if no prefix
#' @keywords internal
build_comment_filter_pattern <- function(comment_prefix) {
  if (is.null(comment_prefix)) {
    return(NULL)
  }
  escaped_prefix <- escape_awk_regex_delimiter(comment_prefix)
  sprintf("/%s/ { next }", escaped_prefix)
}

#' Build awk pattern to skip header line
#'
#' Skips the first non-comment line (header) using a flag-based approach.
#' The flag `header_skipped` must be initialized to 0 in the BEGIN block.
#' This pattern must be placed AFTER the comment filtering pattern.
#'
#' @return Awk pattern that skips the first non-comment line
#' @keywords internal
build_header_skip_pattern <- function() {
  "!header_skipped { header_skipped = 1; next }"
}

#' Build awk code to remove line prefix
#'
#' @param trim_prefix Anchored extended regex matching the prefix to remove
#'   from each line
#' @return Awk gsub() call to remove prefix, or NULL if no prefix
#' @keywords internal
build_trim_prefix_code <- function(trim_prefix) {
  if (is.null(trim_prefix)) {
    return(NULL)
  }
  escaped_prefix <- escape_awk_regex_delimiter(trim_prefix)
  sprintf('gsub(/%s/, "", $0)', escaped_prefix)
}

#' Build awk code for line limit enforcement
#'
#' @param nlines Maximum number of lines to output
#' @return Awk if statement for line limiting, or NULL if no limit
#' @keywords internal
build_line_limit_code <- function(nlines) {
  if (length(nlines) == 0) {
    return(NULL)
  }
  sprintf("if (++output_lines <= max_lines) print $0; else exit")
}

#' Build awk BEGIN block
#'
#' Creates BEGIN block with field separator setup, header skip flag, and
#' optional line counting variables for output limiting.
#'
#' @param sep Field separator character
#' @param nlines Optional output line limit
#' @param skip_header If TRUE, initialize the `header_skipped` flag to 0
#' @param use_command_line_fs If TRUE, FS is set on command line (for
#'   multi-file processing with different separators)
#'
#' @return Awk BEGIN block string
#' @keywords internal
build_awk_begin_block <- function(
  sep,
  nlines = NULL,
  skip_header = TRUE,
  use_command_line_fs = FALSE
) {
  begin_parts <- c()

  # Add FS/OFS if sep is provided and not using command line FS
  if (!is.null(sep) && !use_command_line_fs) {
    begin_parts <- c(
      begin_parts,
      sprintf("FS = \"%s\"", sep),
      sprintf("OFS = \"%s\"", sep)
    )
  } else if (!is.null(sep)) {
    # Only set OFS in BEGIN, FS will be set on command line
    begin_parts <- c(begin_parts, sprintf("OFS = \"%s\"", sep))
  }

  # Add line counting variables if nlines is provided
  if (length(nlines) != 0) {
    begin_parts <- c(
      begin_parts,
      "output_lines = 0",
      sprintf("max_lines = %i", nlines)
    )
  }

  # Add header skip flag if necessary
  if (skip_header) {
    begin_parts <- c(begin_parts, "header_skipped = 0")
  }

  # Return NULL if nothing to put in BEGIN block
  if (length(begin_parts) == 0) {
    return(NULL)
  }

  sprintf("BEGIN{\n  %s\n}", paste(begin_parts, collapse = "\n  "))
}

# =============================================================================
# Component Assemblers
# =============================================================================
# These functions combine primitive builders into larger components.

#' Build the awk command for a read that filters nothing
#'
#' Creates a complete awk command for reading a file without filtering,
#' but with optional line limiting and prefix handling.
#'
#' @param finterface File interface with sep, comment_prefix, trim_prefix
#' @param nlines Optional output line limit
#' @param skip_header If TRUE, skip the header line (first non-comment line)
#'
#' @return Complete awk command string
#' @keywords internal
build_read_only_awk_cmd <- function(
  finterface,
  nlines = NULL,
  skip_header = TRUE
) {
  parts <- c(
    build_awk_begin_block(
      finterface$sep,
      nlines = nlines,
      skip_header = skip_header
    ),
    build_comment_filter_pattern(finterface$comment_prefix),
    if (skip_header) build_header_skip_pattern()
  )

  # Build main block content
  main_block_parts <- c(
    build_trim_prefix_code(finterface$trim_prefix),
    build_line_limit_code(nlines) %||% "print $0"
  )

  if (length(main_block_parts) > 0) {
    main_block <- sprintf(
      "{\n  %s\n}",
      paste(main_block_parts, collapse = "\n  ")
    )
    parts <- c(parts, main_block)
  }

  sprintf(
    "%s '%s' %s",
    get_awk(),
    paste(parts, collapse = "\n"),
    wrap_filename(finterface)
  )
}

#' Wrap filename for awk input
#'
#' For gzipped files, wraps in process substitution: <(zcat file.gz)
#' For regular files, returns filename as-is.
#'
#' @param finterface File interface with filename and gzipped flag
#' @return Filename or process substitution string
#' @keywords internal
wrap_filename <- function(finterface) {
  if (!finterface$gzipped) {
    return(shQuote(finterface$filename, type = "sh"))
  }
  sprintf("<(zcat %s)", shQuote(finterface$filename, type = "sh"))
}

# =============================================================================
# High-Level Interfaces
# =============================================================================

#' Resolve the command a read loads its file with
#'
#' A read that needs no record altered loads the file with `cat` or `zcat`.
#' One that skips a header, drops comment records, trims a prefix or caps its
#' records runs an awk program over it instead.
#'
#' @param finterface File interface object
#' @param nlines Optional output line limit
#' @param skip_header If TRUE, skip the header line (first non-comment line)
#'
#' @return Command string: "cat file", "zcat file.gz", or a complete awk
#'   command
#' @keywords internal
resolve_read_cmd <- function(
  finterface,
  nlines = NULL,
  skip_header = TRUE
) {
  has_prefixes <- !is.null(finterface$comment_prefix) ||
    !is.null(finterface$trim_prefix)
  needs_processing <- has_prefixes || length(nlines) != 0 || skip_header

  if (needs_processing) {
    return(build_read_only_awk_cmd(finterface, nlines, skip_header))
  }
  build_file_read_cmd(finterface)
}

#' Determine column array setup for encoded/prefixed columns
#'
#' Analyzes file interface to determine which columns need splitting (for
#' encoded values like "A;B") or a dropped prefix. Returns awk code to be
#' executed before and after condition evaluation.
#'
#' Encoded columns are split into arrays before condition checks (if needed
#' for filtering), then recombined after. Prefixes are dropped after filtering.
#' Allele columns (ref/alt/allele1/allele2) are upper-cased before the if so
#' filter conditions and the printed output both see canonical values.
#'
#' @param finterface File interface with column_info containing encoding info
#' @param fcondition Optional filter condition (to determine which encoded
#'   columns are needed for condition evaluation)
#'
#' @return List with:
#'   - before_if: awk split() calls for encoded columns used in conditions
#'   - after_if: awk code that drops prefixes and recodes columns
#'   Or NULL if no special column handling needed.
#' @keywords internal
get_awk_column_arrays <- function(
  finterface,
  fcondition = NULL
) {
  if (!"column_info" %in% names(finterface)) {
    return()
  }
  column_info <- finterface$column_info

  has_encoded <- !all(sapply(column_info$decoded_names, is.null))
  has_prefix <- !all(is.na(column_info$dropped_prefix))
  has_alleles <- any(
    column_info$standard_name %in% ALLELE_STANDARD_NAMES,
    na.rm = TRUE
  )

  if (!has_encoded && !has_prefix && !has_alleles) {
    return()
  }

  prefix_code <- column_info[
    !is.na(dropped_prefix),
    drop_prefix_code(
      prefix = dropped_prefix,
      awk_reference = awk_reference,
      quoted = quoted
    )
  ]

  if (!has_encoded) {
    # No encoded columns: native allele toupper goes before the if so
    # conditions see canonical values; the prefix drop stays in after_if.
    return(
      list(
        before_if = build_allele_uppercase_code(column_info)$before_if,
        after_if = prefix_code
      )
    )
  }

  # Determine which encoded columns are used in conditions
  # These need to be split BEFORE condition evaluation
  required_for_if <- column_info[
    get_used_columns(fcondition, finterface),
    encoded_column |> na.omit() |> c() |> unique(),
    on = "name"
  ]

  # Split columns needed for condition evaluation BEFORE the if. Use the
  # column's split_encoding_column so any post-split normalization (e.g. the
  # effect-allele ordering for SNPAlleles) is applied before the condition,
  # not only on output. For plain encoded columns this is the same split()
  # call awk_split_column would emit.
  before_if_splits <- column_info[!sapply(decoded_names, is.null)][
    required_for_if,
    {
      if (.N != 0) {
        split_encoding_column
      } else {
        character(0)
      }
    },
    by = awk_reference,
    on = "name"
  ]$V1

  # Split remaining encoded columns AFTER condition passes (for output)
  after_if_splits <- column_info[!sapply(decoded_names, is.null)][
    !required_for_if,
    {
      if (.N != 0) {
        split_encoding_column
      } else {
        character(0)
      }
    },
    by = awk_reference,
    on = "name"
  ]$V1

  recode_code <- column_info[
    !sapply(decoded_names, is.null),
    {
      if (.N != 0) {
        recode_columns
      }
    },
    by = awk_reference
  ]$V1

  allele_uppercase <- build_allele_uppercase_code(
    column_info,
    required_for_if = required_for_if
  )

  list(
    before_if = c(before_if_splits, allele_uppercase$before_if),
    after_if = c(
      after_if_splits,
      allele_uppercase$after_if,
      # The recode reads the array element into its output field, so a
      # prefix dropped after it stays in the output.
      prefix_code,
      recode_code
    )
  )
}

#' Awk code that drops the prefix a column's values carry
#'
#' A quoted column's values stay quoted.
#'
#' @param prefix The prefix a read drops from the column.
#' @param awk_reference The column's awk field or array element.
#' @param quoted TRUE where the column's values are quoted in the file.
#'
#' @return Character vector of awk statements, one per column.
#' @keywords internal
drop_prefix_code <- function(
  prefix,
  awk_reference,
  quoted
) {
  prefix <- escape_extended_regex(prefix) |>
    escape_awk_regex_delimiter()
  pattern <- data.table::fifelse(
    quoted,
    sprintf('^"%s', prefix),
    sprintf("^%s", prefix)
  )
  replacement <- data.table::fifelse(quoted, '"\\""', '""')
  # A substitution on $0 instead of $1 assigns no field, so awk does not need
  # to rebuild the record.
  data.table::fifelse(
    awk_reference == "$1",
    sprintf("sub(/%s/, %s)", pattern, replacement),
    sprintf("sub(/%s/, %s, %s)", pattern, replacement, awk_reference)
  )
}

#' Build awk uppercase transforms for allele columns
#'
#' For each row in `column_info` whose `standard_name` is `ref`, `alt`,
#' `allele1`, or `allele2`, emit `<ref> = toupper(<ref>)` so values leave
#' awk in canonical upper-case. Native `$N` columns are uppercased before
#' the if-block (so filter conditions also see canonical values). Encoded
#' virtual columns (awk_reference `encodedX[i]`) are uppercased in whichever
#' block already contains their split. The synthesized `nea` ref derived
#' from `allele1`/`allele2` matching is skipped because its source columns
#' are uppercased upstream.
#'
#' @param column_info column_info data.table
#' @param required_for_if Character vector of encoded `input_name`s whose
#'   split lives in the before_if block. NULL when there are no encoded
#'   columns at all.
#' @return List with `before_if` and `after_if` character vectors.
#' @keywords internal
build_allele_uppercase_code <- function(
  column_info,
  required_for_if = NULL
) {
  is_native <- grepl("^\\$[0-9]+$", column_info$awk_reference)
  is_encoded_virtual <- grepl(
    "^encoded[0-9]+\\[[0-9]+\\]$",
    column_info$awk_reference
  )
  is_allele <- column_info$standard_name %in% ALLELE_STANDARD_NAMES

  native <- column_info[
    is_allele & is_native,
    sprintf("%s = toupper(%s)", awk_reference, awk_reference)
  ]

  encoded_alleles <- column_info[is_allele & is_encoded_virtual]
  in_before <- encoded_alleles[
    encoded_column %in% required_for_if,
    sprintf("%s = toupper(%s)", awk_reference, awk_reference)
  ]
  in_after <- encoded_alleles[
    !encoded_column %in% required_for_if,
    sprintf("%s = toupper(%s)", awk_reference, awk_reference)
  ]

  list(
    before_if = c(native, in_before),
    after_if = in_after
  )
}
