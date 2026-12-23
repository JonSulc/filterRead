# =============================================================================
# R Expression to Filter Condition Conversion
# =============================================================================
# These functions convert R expressions to filter_condition objects to then
# generate awk condition code. Includes both high-level conversion
# and low-level atomic condition builders (*_filter_condition).

# =============================================================================
# Filter Condition Internal (R Expression -> Filter Condition Conversion)
# =============================================================================
# These functions convert R expressions (like `pval < 5e-8`) into
# filter_condition objects that can later be evaluated to awk code.
#
# The conversion process:
# 1. R expression is parsed
# 2. Operators are replaced with filter_condition function calls:
#    - `(` -> lp_filter_condition (left paren)
#    - `&` -> and_filter_condition
#    - `|` -> or_filter_condition
#    - `<`, `<=`, `>`, `>=` -> chainable operators
#    - `==` -> eq_filter_condition
#    - `%in%` -> in_filter_condition
# 3. Values are processed (quotes added, prefixes applied)
# 4. Result is a call object with filter_condition class

#' Wrap filter condition in parentheses
#'
#' Creates a new lp_filter_condition wrapping an existing filter_condition.
#' Preserves the build, and takes over the wrapped condition's region set so
#' the wrapper alone records it.
#'
#' @param fcall An existing filter_condition object
#'
#' @return New filter_condition wrapped in lp_filter_condition
#' @keywords internal
lp_wrap_fcondition <- function(
  fcall
) {
  fcondition <- rlang::quo(lp_filter_condition())
  fcondition <- as_filter_condition(fcondition)
  gconstraint <- genomic_constraint(fcall)
  genomic_constraint(fcall) <- NULL
  fcondition[[2]] <- fcall
  class(fcondition) <- c("lp_filter_condition", class(fcondition)) |>
    unique()
  build(fcondition) <- build(fcall)
  genomic_constraint(fcondition) <- gconstraint
  fcondition
}

#' Check if expression is a column name
#'
#' Tests if a call/symbol represents a recognized column name in the file.
#'
#' @param fcall Expression to test
#' @param finterface File interface with column_info
#'
#' @return TRUE if fcall is a single symbol matching a column name
#' @keywords internal
is_column_symbol <- function(
  fcall,
  finterface
) {
  if (length(fcall) != 1) {
    return(FALSE)
  }
  as.character(fcall) %in% finterface$column_info$name
}

# =============================================================================
# Filter Condition Functions (Awk Condition Builders)
# =============================================================================
# These functions are the atomic building blocks for constructing awk
# condition strings. Each function corresponds to an R comparison operator
# and returns a list with:
#   - condition: awk condition string (e.g., "$5 < 5e-8")
#   - variable_arrays: (optional) awk code for loading %in% value arrays
#   - additional_files: (optional) temp files to pass to awk
#
# These functions are called during filter_condition evaluation when
# R expressions are translated to awk syntax.

#' Create a comparison filter function factory
#'
#' Creates a function that builds an awk comparison condition with the
#' given comparator. Where an operand holds several spellings of a value, it
#' builds one comparison per spelling and joins them with `connective`.
#'
#' @param comparator The comparison operator string (e.g., "<", "==")
#' @param connective Awk connective joining the comparisons ("&&" or "||")
#' @return A function that takes left, right and returns a list with condition
#' @keywords internal
make_comparison_filter <- function(comparator, connective = NULL) {
  function(left, right) {
    conditions <- sprintf("%s %s %s", left, comparator, right)
    list(condition = if (length(conditions) == 1L) {
      conditions
    } else {
      sprintf(
        "(%s)",
        paste(conditions, collapse = paste0(" ", connective, " "))
      )
    })
  }
}

#' Build awk less-than condition
#' @param left Left operand (column ref or value)
#' @param right Right operand (column ref or value)
#' @return List with `condition` element: "left < right"
#' @keywords internal
lt_filter_condition <- make_comparison_filter("<")

#' Build awk less-than-or-equal condition
#' @param left Left operand (column ref or value)
#' @param right Right operand (column ref or value)
#' @return List with `condition` element: "left <= right"
#' @keywords internal
lte_filter_condition <- make_comparison_filter("<=")

#' Build awk greater-than condition
#' @param left Left operand (column ref or value)
#' @param right Right operand (column ref or value)
#' @return List with `condition` element: "left > right"
#' @keywords internal
gt_filter_condition <- make_comparison_filter(">")

#' Build awk greater-than-or-equal condition
#' @param left Left operand (column ref or value)
#' @param right Right operand (column ref or value)
#' @return List with `condition` element: "left >= right"
#' @keywords internal
gte_filter_condition <- make_comparison_filter(">=")

#' Build awk equality condition
#' @param left Left operand (column ref, or value in one or more spellings)
#' @param right Right operand (column ref, or value in one or more spellings)
#' @return List with `condition` element: "left == right", or one comparison
#'   per spelling joined with `||`
#' @keywords internal
eq_filter_condition <- make_comparison_filter("==", "||")

#' Build awk not-equal condition
#' @param left Left operand (column ref, or value in one or more spellings)
#' @param right Right operand (column ref, or value in one or more spellings)
#' @return List with `condition` element: "left != right", or one comparison
#'   per spelling joined with `&&`
#' @keywords internal
neq_filter_condition <- make_comparison_filter("!=", "&&")

#' Build awk regex-match condition for grepl
#'
#' Translates `grepl(pattern, column)` into `$N ~ /pattern/` for awk.
#' The pattern must be a length-1 character string. Only `/` is
#' escaped (it is the awk regex-literal delimiter); the rest of the
#' pattern is passed through, so the caller writes awk-compatible
#' POSIX regex syntax.
#'
#' @param pattern Length-1 character vector with the regex pattern.
#' @param column_name Awk column reference (e.g. `"$3"`).
#'
#' @return List with `condition` element: `"$3 ~ /pattern/"`.
#' @keywords internal
grepl_filter_condition <- function(pattern, column_name) {
  if (!is.character(pattern) || length(pattern) != 1) {
    stop("`grepl` filter requires a single character pattern.")
  }
  escaped <- gsub("/", "\\/", pattern, fixed = TRUE)
  list(
    condition = sprintf("%s ~ /%s/", column_name, escaped)
  )
}

#' Build awk regex-match condition for data.table's \%like\%
#'
#' Alias of [grepl_filter_condition()] with operand order flipped so
#' the user can write `column %like% "pattern"` instead of
#' `grepl("pattern", column)`.
#'
#' @param column_name Awk column reference (e.g. `"$3"`).
#' @param pattern Length-1 character vector with the regex pattern.
#' @return List with `condition` element: `"$3 ~ /pattern/"`.
#' @keywords internal
like_filter_condition <- function(column_name, pattern) {
  grepl_filter_condition(pattern, column_name)
}

#' Build awk membership condition (for R \%in\% operator)
#'
#' Creates an awk condition that checks if a column value exists in a set
#' of values. Values are written to a temp file and loaded into an awk
#' associative array for O(1) lookup.
#'
#' @param column_name Awk column reference (e.g., "$3")
#' @param values Vector of values to check membership against
#' @param filename Path for temp file (defaults to tempfile())
#'
#' @return List with:
#'   - condition: awk membership check "(column_name in array)"
#'   - variable_arrays: awk code to load values from file into array
#'   - additional_files: temp file path to pass to awk
#' @keywords internal
in_filter_condition <- function(
  column_name,
  values,
  filename = tempfile()
) {
  filename_handle <- basename(filename)
  # "var" is pasted instead of subbed to avoid issues if the filename does not
  # contain "file"
  variable_handle <- paste0("var", gsub("file", "", filename_handle))

  list(
    variable_arrays = setup_variable_array(values,
      filename        = filename,
      variable_handle = variable_handle
    ),
    condition = sprintf("(%s in %s)", column_name, variable_handle),
    additional_files = filename
  )
}

#' Combine two conditions with AND (&&)
#'
#' @param fcondition1 First condition list
#' @param fcondition2 Second condition list
#' @return Combined condition list with merged arrays/files
#' @keywords internal
and_filter_condition <- function(
  fcondition1,
  fcondition2
) {
  combine_filter_condition(fcondition1, fcondition2, "&&")
}

#' Combine two conditions with OR (||)
#'
#' @param fcondition1 First condition list
#' @param fcondition2 Second condition list
#' @return Combined condition list with merged arrays/files
#' @keywords internal
or_filter_condition <- function(
  fcondition1,
  fcondition2
) {
  combine_filter_condition(fcondition1, fcondition2, "||")
}

#' Generic condition combiner
#'
#' Combines two condition lists with a specified operator, merging their
#' variable_arrays, additional_files and called_step_names.
#'
#' @param fcondition1 First condition list
#' @param fcondition2 Second condition list
#' @param connective Awk connective joining the conditions ("&&" or "||")
#'
#' @return Combined condition list with:
#'   - condition: combined condition string, or NULL when neither operand
#'     carries one
#'   - variable_arrays: merged from both conditions
#'   - additional_files: merged from both conditions
#'   - called_step_names: the materialization steps either condition calls
#' @keywords internal
combine_filter_condition <- function(
  fcondition1,
  fcondition2,
  connective
) {
  conditions <- c(fcondition1$condition, fcondition2$condition)
  list(
    variable_arrays = c(
      fcondition1$variable_arrays,
      fcondition2$variable_arrays
    ),
    condition = if (length(conditions) != 0L) {
      paste(conditions, collapse = paste0(" ", connective, " "))
    },
    additional_files = c(
      fcondition1$additional_files,
      fcondition2$additional_files
    ),
    called_step_names = union(
      fcondition1$called_step_names,
      fcondition2$called_step_names
    )
  )
}
