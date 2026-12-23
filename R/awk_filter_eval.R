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
#' @param column_references Named list mapping column names to awk refs
#' @param steps The materialization steps of the file's columns
#' @param leading_test An environment recording the steps of the first test
#'   the program runs, or NULL; see `materialize_ahead_of_test()`.
#'
#' @return List with components:
#'   - condition: awk condition string (e.g., "$5 < 5e-8 && $1 == 1")
#'   - variable_arrays: awk code for loading %in% arrays
#'   - additional_files: temp files that need to be passed to awk
#'   - called_step_names: the names of the materialization steps the
#'     condition calls
#' @keywords internal
emit_condition <- function(
  fcondition,
  finterface = get_file_interface(fcondition),
  column_references = map_columns_to_awk(finterface),
  steps = resolve_materialization_steps(finterface$column_info),
  leading_test = NULL
) {
  # The tests are emitted in the order the program runs them, the genomic
  # constraint's last, so the first emitted is the one the program runs
  # first.
  holds_or <- !non_genomic_is_and_block(fcondition)
  if (holds_or) {
    # A condition holding an OR is emitted operand by operand, each with its
    # own genomic constraint.
    awk_conditions <- do.call(
      get(fcondition[[1]]),
      lapply(
        fcondition[-1],
        emit_condition,
        column_references = column_references,
        steps = steps,
        leading_test = leading_test
      )
    )
  } else {
    awk_conditions <- emit_non_genomic_condition(
      fcondition,
      column_references = column_references,
      steps = steps,
      leading_test = leading_test
    )
  }
  regions_condition <- emit_genomic_constraint(
    fcondition,
    finterface = finterface,
    column_references = column_references,
    steps = steps,
    leading_test = leading_test
  )
  # or_filter_condition joins its operands with a bare ||, so the children's
  # condition is parenthesized to keep && from binding to the last operand
  # alone.
  if (holds_or &&
    length(regions_condition) != 0L &&
    length(awk_conditions$condition) != 0L) {
    awk_conditions <- lp_filter_condition(awk_conditions)
  }
  and_filter_condition(awk_conditions, regions_condition)
}

#' Emit the non-genomic part of a filter condition as awk
#'
#' Converts filter_condition expressions (excluding the genomic constraint) to
#' awk conditions by evaluating them in an environment where column names
#' resolve to awk column references. A composite condition combines its
#' operands' emissions. Each test is post-processed when it is reached, and
#' calls the materialization steps of the columns it reads ahead of its own
#' comparison: the columns it names, and those its `declared_columns`
#' attribute states.
#'
#' @param fcondition A filter_condition object (excluding genomic parts)
#' @param finterface File interface for column mappings
#' @param column_references Named list mapping column names to awk refs
#' @param steps The materialization steps of the file's columns
#' @param leading_test An environment recording the steps of the first test
#'   the program runs, or NULL; see `materialize_ahead_of_test()`.
#'
#' @return List with the awk `condition`, and the `variable_arrays`,
#'   `additional_files` and `called_step_names` of its tests
#' @keywords internal
emit_non_genomic_condition <- function(
  fcondition,
  finterface = get_file_interface(fcondition),
  column_references = map_columns_to_awk(finterface),
  steps = resolve_materialization_steps(finterface$column_info),
  leading_test = NULL
) {
  # A condition whose every test is genomic is empty, and so is an operand
  # whose every test was moved into the genomic constraint.
  if (length(fcondition) == 0L) {
    return()
  }
  operator <- as.character(fcondition[[1]])
  if (operator %in% unlist(composite_fc_operators)) {
    return(do.call(
      get(operator, envir = asNamespace("filterRead")),
      lapply(
        fcondition[-1],
        emit_non_genomic_condition,
        finterface = finterface,
        column_references = column_references,
        steps = steps,
        leading_test = leading_test
      )
    ))
  }
  fcondition <- post_process(fcondition, finterface)
  tested_columns <- c(
    intersect(all.vars(rlang::get_expr(fcondition)), names(column_references)),
    attr(fcondition, "declared_columns")
  )
  # quo_squash() drops the captured environment so that the unexported
  # constructors resolve here; every value in the test is already a literal.
  rlang::eval_tidy(
    rlang::quo_squash(fcondition),
    data = column_references,
    env = asNamespace("filterRead")
  ) |>
    materialize_ahead_of_test(tested_columns, steps, leading_test)
}

#' Prefix a test with calls to the steps that materialize its columns
#'
#' The calls come ahead of the test's own comparison, so each column it reads
#' is set before the comparison reads it.
#'
#' The steps of the first test the program runs go ahead of the `if`, and no
#' test calls them (see `emit_materialization_steps()`). That test is the
#' first one this function receives with `leading_test`: the call stores the
#' test's steps in `leading_test$step_names`, and every later call leaves them
#' out. The steps ahead of the `if` run on every record, so any test may lead
#' without changing what a read returns; the tests reach this function in the
#' order the program runs them, so the test that leads is the one every record
#' reaches.
#'
#' @param test_awk List with the test's awk `condition`.
#' @param tested_columns The names of the columns the test reads.
#' @param steps The materialization steps of the file's columns.
#' @param leading_test An environment whose `step_names` holds the names of
#'   the steps run ahead of the `if`, NULL until the first test stores them;
#'   or NULL, so that the test calls the steps of every column it reads.
#'
#' @return `test_awk`, its `condition` wrapped as
#'   `(step_a() && step_b() && (condition))` and its `called_step_names`
#'   naming the steps called, which leave out the steps run ahead of the
#'   `if`; `test_awk` unchanged when no step is called.
#' @keywords internal
materialize_ahead_of_test <- function(
  test_awk,
  tested_columns,
  steps,
  leading_test = NULL
) {
  needed_step_names <- select_steps_for(steps, tested_columns)$step_name
  if (!is.null(leading_test) && is.null(leading_test$step_names)) {
    leading_test$step_names <- needed_step_names
  }
  called_step_names <- setdiff(needed_step_names, leading_test$step_names)
  if (length(called_step_names) == 0L) {
    return(test_awk)
  }
  test_awk$condition <- sprintf(
    "(%s && (%s))",
    paste0(called_step_names, "()", collapse = " && "),
    test_awk$condition
  )
  test_awk$called_step_names <- called_step_names
  test_awk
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
#' @param column_references Named list with chr and pos column refs
#' @param steps The materialization steps of the file's columns
#' @param leading_test An environment recording the steps of the first test
#'   the program runs, or NULL; see `materialize_ahead_of_test()`.
#'
#' @return List with the awk `condition`, which calls, ahead of its test, the
#'   materialization steps of `chr` and `pos` that do not run ahead of the
#'   `if`, and names them in `called_step_names`; `list(condition = "0")` when
#'   the regions match nothing. NULL when they impose no constraint: an
#'   unconstrained condition, or positions handled through an RSID index.
#' @keywords internal
emit_genomic_constraint <- function(
  fcondition,
  finterface,
  column_references,
  steps,
  leading_test = NULL
) {
  regions <- genomic_constraint(fcondition)
  if (is_unconstrained(regions)) {
    return()
  }
  # An empty region set matches nothing on an RSID-indexed file as on any
  # other, so that is checked before the RSID bail below.
  if (is_empty_region_set(regions)) {
    return(list(condition = "0"))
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
      column_references,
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
  materialize_ahead_of_test(
    list(condition = regions_fcs),
    tested_columns = c(
      if (any(!is.na(regions$chr))) "chr",
      if (any(1L < regions$start | !is.na(regions$end))) "pos"
    ),
    steps = steps,
    leading_test = leading_test
  )
}

#' Convert one rule to an awk condition
#'
#' Creates the awk condition for one rule: chr equality and position bounds.
#' A general rule, an open end and a start of 1 are each skipped: none of
#' them restricts anything, so there is nothing for awk to test.
#'
#' @param rule List with chr, start, end (chr and end possibly NA)
#' @param column_references Named list with chr and pos column refs
#' @param finterface File interface the chromosome is spelled against
#'
#' @return Character string like
#'   `($1 == "1" || $1 == "chr1") && 1000 <= $2 && $2 <= 2000`
#' @keywords internal
emit_rule <- function(
  rule,
  column_references,
  finterface
) {
  all_fc <- c(
    if (!is.na(rule$chr)) {
      eq_filter_condition(
        column_references$chr,
        resolve_post_processing(rule$chr, "chr", finterface)
      )
    },
    if (1L < rule$start) {
      lte_filter_condition(rule$start, column_references$pos)
    },
    if (!is.na(rule$end)) {
      lte_filter_condition(column_references$pos, rule$end)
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
#' command string. Handles condition evaluation, the materialization steps the
#' condition calls, and command assembly.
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
  finterface <- get_file_interface(fcondition)
  steps <- resolve_materialization_steps(finterface$column_info)
  # materialize_ahead_of_test() records here the steps of the first test the
  # program runs, which run ahead of the `if`.
  leading_test <- new.env()
  fcondition_awk <- fcondition_and_rsid_to_awk(
    fcondition,
    steps = steps,
    leading_test = leading_test
  )
  cmd <- compile_awk_cmd(
    finterface = finterface,
    fcondition_awk = fcondition_awk,
    materialization_awk = emit_materialization_steps(
      finterface$column_info,
      steps = steps,
      called_step_names = fcondition_awk$called_step_names,
      leading_step_names = leading_test$step_names
    ),
    nlines = nlines,
    use_progfile = use_progfile
  )
  # Awk reads the %in% arrays from temp files; the caller removes them, with
  # the program file, once the command has run.
  attr(cmd, "additional_files") <- c(
    fcondition_awk$array_loads$temp_file,
    attr(cmd, "additional_files")
  )
  cmd
}
