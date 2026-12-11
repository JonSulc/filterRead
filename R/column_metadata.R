# These functions detect and configure column metadata for file interfaces:
# - Matching input column names to standard names (chr, pos, pval, etc.)
# - Detecting quoted values and prefixes (e.g., "chr" prefix)
# - Handling encoded columns (multiple values in one column)
# - Setting up allele matching for genetic data
#
# The column_info is a data.table with one row per column a read returns or a
# condition reads. Each column states its column origin, and the facts it
# carries are those of its origin:
#   - field: a field of the file (field_index, quoted); an encoded column, a
#     field packing several values, also carries delimiter, decoded_names and
#     array
#   - decoded: a value an encoded column packs (encoded_column,
#     decoded_position)
#   - derived: the allele derived from allele1, allele2 and the other allele
#     (derived_from)
#   - rsid_index: a coordinate drawn from an rsid index (rsid_column)
# Every column also carries name, input_name, awk_reference,
# possible_prefixes, dropped_prefix and class.

# Allele columns whose values are normalized to upper-case during read.
# Some upstream summary-statistics files store alleles as lowercase, and
# downstream allele harmonization compares case-sensitively, so the
# values are uppered the moment they leave the awk pipeline.
ALLELE_STANDARD_NAMES <- c("ref", "alt", "allele1", "allele2")

#' Build complete column info for a file interface
#'
#' Main orchestrator that detects and configures all column metadata by
#' calling sub-functions for each type of detection.
#'
#' @param finterface File interface object
#' @param standard_names_dt Data.table mapping input names to standard names
#' @param nrecords_to_check Number of records to sample for pattern detection
#'
#' @return data.table with complete column metadata
#' @keywords internal
get_column_info <- function(
  finterface,
  standard_names_dt = summary_stats_standard_names_dt,
  nrecords_to_check = 500
) {
  fields <- read_fields(
    finterface,
    standard_names_dt = standard_names_dt
  )

  data_to_check <- head(finterface, nrecords_to_check)

  fields <- filter_regex_matches(fields, data_to_check)
  add_quoted_column(fields, finterface, nrecords_to_check)
  column_info <- resolve_column_origins(
    fields,
    standard_names_dt = standard_names_dt
  )
  add_awk_references(column_info)
  add_encoding_columns(column_info)
  add_column_prefixes(
    column_info,
    data_to_check,
    standard_names_dt = standard_names_dt
  )
  add_column_classes(column_info, standard_names_dt = standard_names_dt)
  validate_column_info(column_info)
}

#' Check the invariants of a column table
#'
#' A decoded column names an encoded column, one with an array; no two
#' columns split into one array; and each column has a name of its own.
#'
#' @param column_info The column table.
#'
#' @return `column_info`, invisibly.
#' @keywords internal
validate_column_info <- function(column_info) {
  decoded_without_array <- column_info[
    column_origin == "decoded" &
      !encoded_column %in% column_info[!is.na(array), name],
    .(names = toString(name)),
    by = encoded_column
  ]
  if (nrow(decoded_without_array) != 0L) {
    stop(
      "Each decoded column must come from an encoded column with an array.\n",
      "Got: ",
      decoded_without_array[
        ,
        paste(names, "from", encoded_column, collapse = "; ")
      ],
      call. = FALSE
    )
  }
  shared_arrays <- column_info[
    !is.na(array),
    .(names = toString(name), .N),
    by = array
  ][
    N != 1L
  ]
  if (nrow(shared_arrays) != 0L) {
    stop(
      "Each encoded column must split into an array of its own.\n",
      "Got: ",
      shared_arrays[, paste(names, "into", array, collapse = "; ")],
      call. = FALSE
    )
  }
  repeated_names <- column_info[duplicated(name), unique(name)]
  if (length(repeated_names) != 0L) {
    stop(
      "Each column must have a name of its own.\n",
      "Repeated: ", toString(repeated_names),
      call. = FALSE
    )
  }
  invisible(column_info)
}

#' Read the file's fields and the standard names their names map to
#'
#' @param finterface File interface object
#' @param standard_names_dt Data.table mapping the names a file may give a
#'   column to standard names.
#'
#' @return One row per field and standard name or encoding its name maps to:
#'   its `input_name` and `field_index`, and the mapping's facts for it.
#' @keywords internal
read_fields <- function(
  finterface,
  standard_names_dt = summary_stats_standard_names_dt
) {
  fields <- data.table::data.table(
    input_name = head(finterface) |> names()
  )[
    ,
    field_index := seq_len(.N)
  ][]
  standard_names_dt[
    fields,
    on = "input_name"
  ]
}

#' Drop a column's encoding
#'
#' @param column_rows The rows of the fields table for one field, one per
#'   candidate encoding pattern.
#' @return A single row with the encoding facts (`pattern`, `regex`,
#'   `decoded_names`, `delimiter`) cleared.
#' @keywords internal
drop_encoding <- function(column_rows) {
  column_rows[1][
    ,
    c("pattern", "regex", "decoded_names", "delimiter") := .(
      NA_character_, NA_character_, list(c()), NA_character_
    )
  ][]
}

#' Filter columns by regex pattern matching
#'
#' For columns with multiple possible patterns (e.g., encoded columns),
#' checks which pattern matches the actual data values.
#'
#' @param fields The fields, from `read_fields()`.
#' @param data_to_check Sample data for pattern testing
#'
#' @return `fields`, one row per field, with the pattern its values match
#' @keywords internal
filter_regex_matches <- function(
  fields,
  data_to_check
) {
  fields[
    ,
    {
      if (is.na(pattern[[1]])) {
        .SD
      } else {
        if (length(data_to_check[[input_name]]) == 0L) {
          # No values to match a pattern against: decoding would be a
          # guess, so the column is read as the file holds it.
          drop_encoding(.SD)
        } else {
          # Check which regex patterns match all values in the column
          row_match <- .SD[
            resolve_single_column_regex(regex, data_to_check[[input_name]])
          ]
          if (nrow(row_match) == 0) {
            drop_encoding(.SD)
          } else if (1 < nrow(row_match)) {
            warning(
              "Column ", input_name, " matches multiple regex patterns:\n",
              paste(row_match$regex, collapse = "\n"), "\n\n",
              "Using first."
            )
            row_match[1]
          } else {
            row_match
          }
        }
      }
    },
    by = input_name
  ]
}

#' Resolve which regex patterns every column value matches
#'
#' @param regexes Vector of regex patterns to test
#' @param column_data Vector of values from the column
#'
#' @return Logical vector: TRUE for patterns matching all values
#' @keywords internal
resolve_single_column_regex <- function(
  regexes,
  column_data
) {
  sapply(regexes, \(regex) {
    grepl(regex, column_data) |>
      all()
  })
}

#' Add quoted column indicator
#'
#' @param fields The fields (modified in place)
#' @param finterface File interface for reading data
#' @param nrecords_to_check Number of records sampled
#'
#' @return Invisible fields (modified by reference)
#' @keywords internal
add_quoted_column <- function(
  fields,
  finterface,
  nrecords_to_check = 500
) {
  fields[
    ,
    quoted := are_values_quoted(finterface, nrecords_to_check)[input_name]
  ][] |>
    invisible()
}

#' Detect which columns have quoted values
#'
#' A column is quoted where every value it carries is. A value a record does
#' not carry is written unquoted, so it is read as evidence of neither.
#'
#' @param finterface File interface object
#' @param nrecords_to_check Number of records sampled
#'
#' @return Named logical vector: TRUE for quoted columns
#' @keywords internal
are_values_quoted <- function(
  finterface,
  nrecords_to_check = 500
) {
  quoted_values <- head(finterface, nlines = nrecords_to_check, quote = "") |>
    sapply(\(values) {
      carried <- values[!is.na(values) & nzchar(values)]
      length(carried) != 0L && all(stringr::str_detect(carried, "\""))
    })
  names(quoted_values) <- names(quoted_values) |>
    stringr::str_replace_all("\"", "")
  quoted_values
}

#' Add each column's prefix to column_info
#'
#' Attaches the prefixes a column's standard name declares its values may
#' carry, and records the one the sampled values carry as `dropped_prefix`. A
#' read drops what `dropped_prefix` names. A column that is no standard column
#' takes no prefixes.
#'
#' A derived column and a coordinate drawn from an rsid index still take the
#' declaration, but nothing is sampled for them, so they record no dropped
#' prefix.
#'
#' @param column_info data.table with column metadata (modified in place)
#' @param data_to_check Sample data for prefix detection
#' @param standard_names_dt Data.table mapping input names to standard names;
#'   the prefix declarations are read from it by standard name
#'
#' @return Invisible column_info (modified by reference)
#' @keywords internal
add_column_prefixes <- function(
  column_info,
  data_to_check,
  standard_names_dt = summary_stats_standard_names_dt
) {
  declared_prefixes <- unique(
    standard_names_dt[!is.na(standard_name)],
    by = "standard_name"
  )[
    ,
    .(name = standard_name, possible_prefixes)
  ]
  column_info[
    ,
    possible_prefixes := declared_prefixes[
      column_info,
      possible_prefixes,
      on = "name"
    ]
  ][
    ,
    dropped_prefix := NA_character_
  ][
    lengths(possible_prefixes) != 0L & column_origin %in% c("field", "decoded"),
    dropped_prefix := resolve_dropped_prefix(
      possible_prefixes[[1]],
      resolve_column_values(name, column_info, data_to_check),
      column = name,
      allow_inconsistent = name == "chr"
    ),
    by = name
  ][] |>
    invisible()
}

#' Add each column's declared class to column_info
#'
#' Sets `class` on every column whose standard name declares one, a decoded
#' column and a column drawn from an rsid index included.
#'
#' @param column_info data.table with column metadata (modified in place)
#' @param standard_names_dt Data.table mapping input names to standard names;
#'   the class declarations are read from it by standard name
#'
#' @return Invisible column_info (modified by reference)
#' @keywords internal
add_column_classes <- function(
  column_info,
  standard_names_dt = summary_stats_standard_names_dt
) {
  declared_classes <- standard_names_dt[
    !is.na(standard_name) & !is.na(class),
    .(name = standard_name, class)
  ] |>
    unique(by = "name")
  column_info[
    declared_classes,
    class := i.class,
    on = "name"
  ][] |>
    invisible()
}

#' Resolve a column's values from the sampled records
#'
#' A field's values are its own. A decoded column's are its encoded column's
#' values split on that column's delimiter, taken at the decoded column's
#' position. The delimiter is a pattern, as awk's `split()` reads it.
#'
#' @param column_name The name of a field or a decoded column.
#' @param column_info The column table.
#' @param data_to_check Sample data, keyed on input name.
#'
#' @return Character vector of the column's sampled values
#' @keywords internal
resolve_column_values <- function(
  column_name,
  column_info,
  data_to_check
) {
  column <- column_info[column_name, on = "name"]
  if (column$column_origin != "decoded") {
    return(as.character(data_to_check[[column$input_name]]))
  }
  encoded <- column_info[column$encoded_column, on = "name"]
  strsplit(
    as.character(data_to_check[[encoded$input_name]]),
    encoded$delimiter
  ) |>
    vapply(`[`, character(1), column$decoded_position)
}

#' Resolve the prefix a read drops from a column
#'
#' A column carries one of the prefixes its standard name declares, or none.
#' Carrying two of them errors, and so does carrying one inconsistently unless
#' `allow_inconsistent`.
#'
#' @param prefixes The prefixes the column's standard name declares.
#' @param values The column's sampled values.
#' @param column The column's name, for the messages.
#' @param allow_inconsistent TRUE to accept a column carrying the prefix on
#'   some values and not others.
#'
#' @return The prefix the values carry, or NA where they carry none.
#' @keywords internal
resolve_dropped_prefix <- function(
  prefixes,
  values,
  column,
  allow_inconsistent
) {
  carried <- Filter(
    \(prefix) any(startsWith(values, prefix), na.rm = TRUE),
    prefixes
  )
  if (length(carried) == 0L) {
    return(NA_character_)
  }
  if (1L < length(carried)) {
    stop(
      "Column ", column, " carries more than one declared prefix (",
      paste(encodeString(carried, quote = "\""), collapse = " and "),
      "), so a read has no single prefix to drop.",
      call. = FALSE
    )
  }
  if (!allow_inconsistent &&
    !all(startsWith(values, carried), na.rm = TRUE)) {
    stop(
      "Column ", column, " carries the prefix ",
      encodeString(carried, quote = "\""),
      " on some values and not others, so a read would return it in two ",
      "spellings.",
      call. = FALSE
    )
  }
  carried
}

#' The awk expression naming where a column's value sits
#'
#' A field, encoded or not, sits in its field. A decoded column sits in
#' the element of its encoded column's array at its position. Where the
#' encoded column is quoted, that element is one further on: the split takes
#' the opening quote as a delimiter, which leaves an empty first element. A
#' derived allele sits in an awk variable, `nea` for `ref` and `ea` for `alt`.
#' A coordinate drawn from an rsid index sits nowhere in the record.
#'
#' @param column_origin The columns' origins.
#' @param name The columns' names.
#' @param field_index The index of a field.
#' @param array The array a decoded column's encoded column splits into.
#' @param decoded_position A decoded column's position among its encoded
#'   column's decoded names.
#' @param encoded_quoted TRUE where a decoded column's encoded column is
#'   quoted.
#'
#' @return Character vector of awk expressions, NA for a coordinate drawn
#'   from an rsid index.
#' @keywords internal
emit_awk_reference <- function(
  column_origin,
  name,
  field_index = NA_integer_,
  array = NA_character_,
  decoded_position = NA_integer_,
  encoded_quoted = FALSE
) {
  data.table::fcase(
    column_origin == "field", paste0("$", field_index),
    column_origin == "decoded", sprintf(
      "%s[%i]",
      array,
      decoded_position + data.table::fcoalesce(encoded_quoted, FALSE)
    ),
    column_origin == "derived" & name == "ref", "nea",
    column_origin == "derived", "ea",
    default = NA_character_
  )
}

#' Add each column's awk reference to column_info
#'
#' @param column_info The column table (modified in place).
#'
#' @return Invisible column_info (modified by reference)
#' @keywords internal
add_awk_references <- function(column_info) {
  encoded <- column_info[!is.na(array)]
  encoded_at <- match(column_info$encoded_column, encoded$name)
  column_info[
    ,
    awk_reference := emit_awk_reference(
      column_origin,
      name = name,
      field_index = field_index,
      array = encoded$array[encoded_at],
      decoded_position = decoded_position,
      encoded_quoted = encoded$quoted[encoded_at]
    )
  ][] |>
    invisible()
}

#' Add the awk code that populates the decoded and derived columns
#'
#' Writes, for each encoded column, the `split()` into its array and the
#' recode that prints its decoded columns after it, and for a derived allele,
#' its derivation and the recode that prints it after the allele it is derived
#' against.
#'
#' @param column_info The column table (modified in place).
#'
#' @return Invisible column_info (modified by reference)
#' @keywords internal
add_encoding_columns <- function(
  column_info
) {
  column_info[
    ,
    c("split_encoding_column", "recode_columns") := NA_character_
  ][
    !is.na(array),
    split_encoding_column := sprintf(
      "split(%s, %s, \"%s\")",
      awk_reference,
      array,
      # Adding the column's quotes to the set of delimiters drops them at the
      # same time
      data.table::fifelse(
        data.table::fcoalesce(quoted, FALSE),
        paste0(delimiter, "|\\\""),
        delimiter
      )
    )
  ][]

  decoded_references <- column_info[
    column_origin == "decoded",
    .(references = paste(awk_reference, collapse = " OFS ")),
    by = .(name = encoded_column)
  ]
  column_info[
    decoded_references,
    recode_columns := sprintf(
      "%s = %s OFS %s",
      awk_reference,
      awk_reference,
      i.references
    ),
    on = "name"
  ][]

  derived_inputs <- column_info[
    column_info[column_origin == "derived", unlist(derived_from)],
    awk_reference,
    on = "name"
  ]
  column_info[
    column_origin == "derived",
    c("split_encoding_column", "recode_columns") := .(
      derive_other_allele_code(
        a1_reference = derived_inputs[1],
        a2_reference = derived_inputs[2],
        known_reference = derived_inputs[3],
        derived_reference = awk_reference
      ),
      sprintf(
        "%s = %s OFS %s",
        derived_inputs[3],
        derived_inputs[3],
        awk_reference
      )
    )
  ][] |>
    invisible()
}

#' Get column names from file interface
#'
#' @param finterface File interface object
#' @param raw If TRUE, return the file's header text rather than the
#'   standardized names.
#' @param add_rsid_genomic_columns If FALSE, drop the chr/pos columns an
#'   rsid-indexed file draws from the tabix index, leaving the columns the
#'   file itself carries.
#'
#' @return Character vector of column names
#' @keywords internal
column_names <- function(
  finterface,
  raw = FALSE,
  add_rsid_genomic_columns = TRUE
) {
  col_info <- finterface$column_info %||% get_column_info(finterface)
  if (!add_rsid_genomic_columns) {
    col_info <- col_info[column_origin != "rsid_index"]
  }
  if (raw) {
    return(col_info[column_origin == "field", input_name])
  }
  col_info$name
}

#' Pull fread `colClasses` overrides from column_info
#'
#' Returns a list keyed by R class, with each entry holding the
#' positional indices of the output columns that should be read as
#' that class (e.g. `chr` and REGENIE `EXTRA` pinned to character). Uses
#' positions because fread parses `colClasses` against the input
#' stream's header, and awk strips the header before fread sees it.
#' Returns NULL when no overrides apply.
#'
#' @param finterface File interface object.
#' @param add_rsid_genomic_columns FALSE where the read leaves out the chr/pos
#'   columns an rsid-indexed file draws from the tabix index, so the positions
#'   count only the columns the file itself carries.
#' @return Named list of integer vectors, or NULL if no overrides
#'   apply.
#' @keywords internal
column_class_overrides <- function(
  finterface,
  add_rsid_genomic_columns = TRUE
) {
  col_info <- finterface$column_info
  if (is.null(col_info)) {
    return(NULL)
  }
  if (!add_rsid_genomic_columns) {
    col_info <- col_info[column_origin != "rsid_index"]
  }
  output_cols <- col_info[, "class"][, idx := seq_len(.N)][]
  if (all(is.na(output_cols$class))) {
    return(NULL)
  }
  matches <- output_cols[!is.na(class)]
  split(matches$idx, matches$class)
}
