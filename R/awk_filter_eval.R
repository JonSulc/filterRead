# =============================================================================
# Filter Condition Evaluation (R expression -> awk condition)
# =============================================================================
# These functions convert R filter_condition objects into awk condition strings.
# They handle both regular conditions (pval < 5e-8) and region set filters.

#' Emit a filter condition, its genomic constraint included, as awk
#'
#' Main entry point for converting a filter_condition (with its genomic
#' constraint) to awk condition strings. Handles both composite conditions
#' (AND/OR trees) and atomic conditions.
#'
#' @param fcondition A filter_condition object (call-like structure)
#' @param finterface File interface for column mappings
#' @param column_indices Named list mapping column names to awk refs
#'
#' @return List with components:
#'   - condition: awk condition string (e.g., "$5 < 5e-8 && $1 == 1")
#'   - variable_arrays: awk code for loading %in% arrays
#'   - additional_files: temp files that need to be passed to awk
#' @keywords internal
emit_condition <- function(
  fcondition,
  finterface = get_file_interface(fcondition),
  column_indices = get_column_indices(finterface)
) {
  # For non-AND blocks (i.e., OR at top level), recursively process children
  if (!non_genomic_is_and_block(fcondition)) {
    awk_conditions <- do.call(
      get(fcondition[[1]]),
      lapply(
        fcondition[-1],
        emit_condition,
        column_indices = column_indices
      )
    )
    regions_condition <- emit_genomic_constraint(
      fcondition,
      finterface = finterface,
      column_indices = column_indices
    )
    if (length(regions_condition) != 0L) {
      # or_filter_condition joins its operands with a bare ||, so the
      # children's condition is parenthesized to keep && from binding to
      # the last operand alone.
      awk_conditions$condition <- c(
        if (length(awk_conditions$condition) != 0L) {
          sprintf("(%s)", awk_conditions$condition)
        },
        regions_condition
      ) |>
        paste(collapse = " && ")
    }
    return(awk_conditions)
  }
  # For AND blocks, emit the non-genomic conditions first
  awk_conditions <- emit_non_genomic_condition(
    fcondition,
    column_indices = column_indices
  )
  # Then add the rule conditions (chr == X && Y <= pos && pos <= Z)
  awk_conditions$condition <- c(
    awk_conditions$condition,
    emit_genomic_constraint(
      fcondition,
      finterface = finterface,
      column_indices = column_indices
    )
  )
  # Drop empty fragments before combining: paste on a list containing
  # zero-length elements emits the literal "character(0)" because R coerces
  # each empty vector to a string. Empty conditions reduce to NULL so
  # downstream codegen can omit the wrapping `if (...)`.
  awk_conditions$condition <- unlist(awk_conditions$condition)
  if (length(awk_conditions$condition) == 0) {
    awk_conditions$condition <- NULL
  } else {
    awk_conditions$condition <- paste(awk_conditions$condition,
      collapse = " && "
    )
  }
  awk_conditions
}

#' Emit the non-genomic part of a filter condition as awk
#'
#' Converts filter_condition expressions (excluding the genomic constraint) to
#' awk conditions by evaluating them in an environment where column names
#' resolve to awk column references.
#'
#' @param fcondition A filter_condition object (excluding genomic parts)
#' @param finterface File interface for column mappings
#' @param column_indices Named list mapping column names to awk refs
#'
#' @return List with condition string and optional variable_arrays/files
#' @keywords internal
emit_non_genomic_condition <- function(
  fcondition,
  finterface = get_file_interface(fcondition),
  column_indices = get_column_indices(finterface)
) {
  if (length(fcondition) == 0) {
    return()
  }
  # The atomic constructors (in_filter_condition, eq_filter_condition, ...)
  # and the &/| combinators are unexported, so they only resolve in this
  # package's namespace. quo_squash flattens the post-processed tree --
  # including the nested quosures of composite conditions -- into a bare
  # expression so eval_tidy honors `env` instead of each quosure's captured
  # environment (which under library() cannot see the constructors). Column
  # symbols still resolve through the `column_indices` data mask; all
  # user-supplied values were reduced to literals during construction.
  rlang::eval_tidy(
    rlang::quo_squash(post_process(fcondition)),
    data = column_indices,
    env = asNamespace("filterRead")
  )
}

#' Convert a condition's genomic constraint to awk
#'
#' Translates the regions a filter_condition constrains into awk conditions.
#' Each region becomes a condition like
#' `$1 == "1" && 1000 <= $2 && $2 <= 2000`, combined with OR for multiple
#' regions.
#'
#' @param fcondition A filter_condition carrying the genomic constraint to
#'   translate
#' @param finterface File interface (used to check RSID matching)
#' @param column_indices Named list with chr and pos column refs
#'
#' @return Character string with the awk condition, `"0"` when the regions
#'   match nothing, or NULL when they impose no constraint: an unconstrained
#'   condition, or positions handled through an RSID index
#' @keywords internal
emit_genomic_constraint <- function(
  fcondition,
  finterface,
  column_indices
) {
  regions <- genomic_constraint(fcondition)
  if (is_unconstrained(regions)) {
    return()
  }
  # An empty region set matches nothing on an RSID-indexed file as on any
  # other, so that is checked before the RSID bail below.
  if (is_empty_region_set(regions)) {
    return("0")
  }
  # Positions on an RSID-indexed file are handled through the index
  if (needs_rsid_matching(finterface)) {
    return()
  }
  # Convert each rule to an awk condition, combine with ||
  regions_fcs <- regions[
    ,
    emit_rule(
      .(chr = chr, start = start, end = end),
      column_indices,
      finterface
    ),
    by = .I # Could be improved if vectorized
  ][, -"I"] |>
    unlist()
  regions_fcs <- paste(regions_fcs, collapse = " || ")
  # Wrap multiple regions in parentheses for correct precedence
  if (1 < nrow(regions)) {
    regions_fcs <- sprintf("(%s)", regions_fcs)
  }
  # A set stored as its complement inverts the match: keep the records that
  # fall outside its rules.
  if (is_complement(regions)) {
    regions_fcs <- sprintf("!(%s)", regions_fcs)
  }
  regions_fcs
}

#' Convert one rule to an awk condition
#'
#' Creates the awk condition for one rule: chr equality and position bounds.
#' A general rule, an open end and a start of 1 are each skipped: none of
#' them restricts anything, so there is nothing for awk to test.
#'
#' @param rule List with chr, start, end (chr and end possibly NA)
#' @param column_indices Named list with chr and pos column refs
#' @param finterface File interface the chromosome is spelled against
#'
#' @return Character string like
#'   `($1 == "1" || $1 == "chr1") && 1000 <= $2 && $2 <= 2000`
#' @keywords internal
emit_rule <- function(
  rule,
  column_indices,
  finterface
) {
  all_fc <- c(
    if (!is.na(rule$chr)) {
      eq_filter_condition(
        column_indices$chr,
        resolve_post_processing(rule$chr, "chr", finterface)
      )
    },
    if (1L < rule$start) {
      lte_filter_condition(rule$start, column_indices$pos)
    },
    if (!is.na(rule$end)) {
      lte_filter_condition(column_indices$pos, rule$end)
    }
  )
  if (is.null(all_fc)) {
    return()
  }
  paste(all_fc, collapse = " && ")
}

# =============================================================================
# Main Entry Points (filter_condition -> awk command)
# =============================================================================

#' Convert filter condition to complete awk command
#'
#' Main entry point for translating a filter_condition into a runnable awk
#' command string. Handles column array setup, condition evaluation, and
#' command assembly.
#'
#' @param fcondition A filter_condition object
#' @inheritParams compile_awk_cmd
#'
#' @return Character string with complete awk command ready for execution
#' @keywords internal
fcondition_to_awk <- function(
  fcondition,
  nlines = NULL,
  use_progfile = TRUE
) {
  # Determine which columns need array splitting (for encoded columns)
  column_arrays <- get_awk_column_arrays(
    get_file_interface(fcondition),
    fcondition = fcondition
  )

  # Convert condition to awk and assemble full command. The bundle's array_loads
  # carry any tempfiles created for %in% matching; expose them on the returned
  # command so callers can clean up after fread consumes them.
  fcondition_awk <- fcondition_and_rsid_to_awk(fcondition)
  cmd <- compile_awk_cmd(
    finterface = get_file_interface(fcondition),
    fcondition_awk = fcondition_awk,
    column_arrays_before_conditions = column_arrays$before_if,
    column_arrays_after_conditions = column_arrays$after_if,
    nlines = nlines,
    use_progfile = use_progfile
  )
  attr(cmd, "additional_files") <- c(
    fcondition_awk$array_loads$temp_file,
    attr(cmd, "additional_files")
  )
  cmd
}
