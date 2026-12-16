#' Build the column table from the file's fields
#'
#' Each column is supplied by the first of these the file offers, checked in
#' order:
#'
#' 1. a field with the column's name;
#' 2. a field whose name maps to it, in the order `standard_names_dt` lists
#'    the names;
#' 3. an encoded column that decodes it, the leftmost if several do;
#' 4. for `ref` or `alt`, whichever of `allele1` and `allele2` the other is
#'    not;
#' 5. for `chr` and `pos`, the rsid index.
#'
#' Once a column is supplied, nothing later in the order supplies it again: a
#' field whose name maps to it keeps the name the file gives it, an encoded
#' column does not decode it, and an encoded column left with nothing to
#' decode is not split.
#'
#' Each encoded column is followed by its decoded columns, a derived allele
#' follows the allele it is derived against, and the coordinates drawn from an
#' rsid index precede the rsid column.
#'
#' @param fields One row per field of the file: its name and index, the
#'   standard names and encoding it was matched to, and whether its values are
#'   quoted.
#' @param standard_names_dt Data.table mapping the names a file may give a
#'   column to standard names.
#'
#' @return The column table, one row per column.
#' @keywords internal
resolve_column_origins <- function(
  fields,
  standard_names_dt = summary_stats_standard_names_dt
) {
  fields <- data.table::copy(fields)[
    ,
    c("column_origin", "derived_from", "rsid_column") := .(
      "field",
      vector("list", .N),
      NA_character_
    )
  ][]
  decoded_columns <- fields[
    lengths(decoded_names) != 0L,
    .(
      name = as.character(unlist(decoded_names)),
      column_origin = "decoded",
      quoted = FALSE,
      encoded_column = rep(input_name, lengths(decoded_names)),
      decoded_position = as.integer(unlist(lapply(decoded_names, seq_along))),
      field_index = rep(field_index, lengths(decoded_names))
    )
  ]
  suppliers <- resolve_column_suppliers(
    fields,
    decoded_columns = decoded_columns,
    standard_names_dt = standard_names_dt
  )

  fields[
    ,
    name := input_name
  ][
    suppliers[column_origin == "field"],
    name := i.name,
    on = "field_index"
  ][]
  decoded_columns <- decoded_columns[
    suppliers[
      column_origin == "decoded",
      .(name, field_index, decoded_position)
    ],
    on = c("name", "field_index", "decoded_position"),
    nomatch = NULL
  ]

  # An encoded column with no decoded column left is not split.
  fields[
    !input_name %in% decoded_columns$encoded_column,
    c("decoded_names", "delimiter") := .(list(NULL), NA_character_)
  ][
    lengths(decoded_names) != 0L,
    array := sprintf("encoded%i", seq_len(.N))
  ][]

  # A decoded column carries its encoded column's field_index until sorted, and
  # sorts after it: an encoded column's decoded_position is NA, which
  # setorder() places first.
  column_info <- list(fields, decoded_columns) |>
    data.table::rbindlist(fill = TRUE, use.names = TRUE) |>
    data.table::setorder(field_index, decoded_position)
  column_info[column_origin == "decoded", field_index := NA_integer_][]
  column_info <- insert_derived_allele(column_info) |>
    insert_rsid_index_columns()
  column_info[
    ,
    c("standard_name", "pattern", "regex") := NULL
  ][] |>
    data.table::setcolorder(c("name", "column_origin", "input_name"))
}

#' Resolve the supplier of each standard column and decoded name
#'
#' @inheritParams resolve_column_origins
#' @param decoded_columns One row per decoded column of each encoded column.
#' @return One row per standard column or decoded name a field or a decoded
#'   column supplies: its `name`, its supplier's `column_origin`, and the
#'   supplier's `field_index` (an encoded column's, for a decoded column) and
#'   `decoded_position`.
#' @keywords internal
resolve_column_suppliers <- function(
  fields,
  decoded_columns,
  standard_names_dt
) {
  # Each standard name and decoded name maps to itself, so a field with the
  # column's name supplies it whether or not the mapping lists that name: a
  # field named `odds_ratio` supplies `odds_ratio` beside `OR`, and a field
  # named `build` supplies `build`, which an encoded column then does not
  # decode.
  standard_names <- standard_names_dt[!is.na(standard_name)]
  name_mapping <- list(
    standard_names[, .(name = standard_name, input_name = standard_name)],
    standard_names[, .(name = standard_name, input_name)],
    decoded_columns[, .(name, input_name = name)]
  ) |>
    data.table::rbindlist() |>
    unique(by = c("name", "input_name"))
  name_mapping[, mapping_precedence := seq_len(.N), by = name][]

  mapped_fields <- name_mapping[
    fields[
      lengths(decoded_names) == 0L,
      .(
        # A field whose name maps to no standard name is matched by its own
        # name, which only a decoded name's row carries.
        name = data.table::fcoalesce(standard_name, input_name),
        input_name,
        column_origin,
        field_index
      )
    ],
    .(
      name,
      column_origin,
      field_index,
      decoded_position = NA_integer_,
      origin_precedence = data.table::fifelse(input_name == name, 1L, 2L),
      mapping_precedence
    ),
    on = c("name", "input_name"),
    nomatch = NULL
  ]

  list(
    mapped_fields,
    decoded_columns[
      ,
      .(
        name,
        column_origin,
        field_index,
        decoded_position,
        origin_precedence = 3L,
        mapping_precedence = NA_integer_
      )
    ]
  ) |>
    data.table::rbindlist(use.names = TRUE) |>
    data.table::setorder(origin_precedence, mapping_precedence, field_index) |>
    unique(by = "name")
}

#' Insert the allele derived from allele1, allele2 and the other allele
#'
#' A file carrying `allele1`, `allele2` and one of `ref` and `alt`, and
#' nothing else supplying the other, derives it: whichever of `allele1` and
#' `allele2` the allele it carries is not. The derived column follows that
#' allele, and is quoted where `allele1` and `allele2` both are.
#'
#' @param column_info The column table.
#'
#' @return The column table, with the derived allele where it applies.
#' @keywords internal
insert_derived_allele <- function(column_info) {
  known_allele <- intersect(c("ref", "alt"), column_info$name)
  if (length(known_allele) != 1L ||
    !all(c("allele1", "allele2") %in% column_info$name)) {
    return(column_info)
  }
  known_at <- column_info[, which(name == known_allele)]
  list(
    column_info[seq_len(known_at)],
    data.table::data.table(
      name = setdiff(c("ref", "alt"), known_allele),
      column_origin = "derived",
      quoted = column_info[c("allele1", "allele2"), all(quoted), on = "name"],
      derived_from = list(c("allele1", "allele2", known_allele))
    ),
    column_info[-seq_len(known_at)]
  ) |>
    data.table::rbindlist(fill = TRUE, use.names = TRUE)
}

#' Insert the coordinates drawn from an rsid index
#'
#' A file whose rsid column holds rsids reads the `chr` and `pos` no other
#' column supplies from the rsid index. Those columns precede the rsid column.
#'
#' @param column_info The column table, `regex` still set on each field whose
#'   values matched a pattern.
#'
#' @return The column table, with the coordinates drawn from the rsid index.
#' @keywords internal
insert_rsid_index_columns <- function(column_info) {
  rsid_at <- column_info[, which(name == "rsid" & !is.na(regex))]
  missing_coordinates <- setdiff(c("chr", "pos"), column_info$name)
  if (length(rsid_at) != 1L || length(missing_coordinates) == 0L) {
    return(column_info)
  }
  list(
    column_info[seq_len(rsid_at - 1L)],
    data.table::data.table(
      name = missing_coordinates,
      column_origin = "rsid_index",
      quoted = FALSE,
      rsid_column = "rsid"
    ),
    column_info[rsid_at:.N]
  ) |>
    data.table::rbindlist(fill = TRUE, use.names = TRUE)
}
