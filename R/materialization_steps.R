#' Resolve the steps that materialize a file's columns and shape what a read
#' returns
#'
#' One step per piece of column work, each taking one of these actions:
#'
#' - `decode`: split an encoded column into its array, which materializes its
#'   decoded columns;
#' - `uppercase`: upper-case an allele column a field or a decoded column
#'   supplies;
#' - `derive`: derive an allele from `allele1`, `allele2` and the other allele;
#' - `drop_prefix`: drop the prefix a column's values carry from what a read
#'   returns;
#' - `recode`: append an encoded column's decoded columns to what a read
#'   returns, after the encoded column;
#' - `append`: append a derived allele to what a read returns, after the
#'   allele it is derived against.
#'
#' A step's prerequisites are the earlier steps that change a column it reads,
#' and each action reads only what the actions before it change, so the steps
#' are in an order in which each follows its prerequisites. `drop_prefix`,
#' `recode` and `append` change only what a read returns, which no condition
#' reads. The table is computed from the column table whenever a program is
#' built, and never stored.
#'
#' @param column_info The column table.
#'
#' @return A data.table with one row per step:
#'   - `step_name`: the action and a suffix joined by `_`, the suffix being
#'     the array for `decode` and `recode` and `for_column` otherwise;
#'   - `action`;
#'   - `for_column`: the name of the column the step is for, whose facts its
#'     awk is written from;
#'   - `changed_columns`: the names of the columns it changes;
#'   - `prerequisite_steps`: the names of the steps that run before it;
#'   - `changes_output_only`: TRUE where the step changes only what a read
#'     returns.
#' @keywords internal
resolve_materialization_steps <- function(column_info) {
  steps <- list(
    resolve_decode_steps(column_info),
    resolve_uppercase_steps(column_info),
    resolve_derive_steps(column_info),
    resolve_drop_prefix_steps(column_info),
    resolve_recode_steps(column_info),
    resolve_append_steps(column_info)
  ) |>
    data.table::rbindlist()
  steps[
    ,
    prerequisite_steps := lapply(
      seq_len(.N),
      \(i) {
        earlier <- seq_len(i - 1L)
        changes_what_is_read <- vapply(
          changed_columns[earlier],
          \(changed) any(changed %in% read_columns[[i]]),
          logical(1)
        )
        step_name[earlier][changes_what_is_read]
      }
    )
  ][
    ,
    changes_output_only := action %in% c("drop_prefix", "recode", "append")
  ][
    ,
    read_columns := NULL
  ][]
}

#' Resolve one action's materialization steps
#'
#' @param action The steps' action.
#' @param for_column The names of the columns the steps are for.
#' @param name_suffix What the steps' names end in.
#' @param read_columns,changed_columns Lists of the names of the columns each
#'   step reads and changes.
#'
#' @return A data.table with one row per step: `step_name`, `action`,
#'   `for_column`, `read_columns` and `changed_columns`.
#' @keywords internal
tabulate_steps <- function(
  action,
  for_column,
  name_suffix = for_column,
  read_columns,
  changed_columns
) {
  data.table::data.table(
    step_name = paste(action, name_suffix, sep = "_"),
    action = rep(action, length(for_column)),
    for_column = for_column,
    read_columns = read_columns,
    changed_columns = changed_columns
  )
}

#' @rdname tabulate_steps
#' @param column_info The column table.
resolve_decode_steps <- function(column_info) {
  column_info[
    !is.na(array),
    tabulate_steps(
      "decode",
      for_column = name,
      name_suffix = array,
      read_columns = as.list(name),
      changed_columns = lapply(
        name,
        \(encoded_name) column_info[encoded_column %in% encoded_name, name]
      )
    )
  ]
}

#' @rdname tabulate_steps
resolve_uppercase_steps <- function(column_info) {
  # A derived allele is derived from upper-cased alleles, so it needs no
  # upper-casing of its own.
  column_info[
    name %in% ALLELE_STANDARD_NAMES & column_origin %in% c("field", "decoded"),
    tabulate_steps(
      "uppercase",
      for_column = name,
      read_columns = as.list(name),
      changed_columns = as.list(name)
    )
  ]
}

#' @rdname tabulate_steps
resolve_derive_steps <- function(column_info) {
  column_info[
    column_origin == "derived",
    tabulate_steps(
      "derive",
      for_column = name,
      read_columns = derived_from,
      changed_columns = as.list(name)
    )
  ]
}

#' @rdname tabulate_steps
resolve_drop_prefix_steps <- function(column_info) {
  column_info[
    !is.na(dropped_prefix),
    tabulate_steps(
      "drop_prefix",
      for_column = name,
      read_columns = as.list(name),
      changed_columns = as.list(name)
    )
  ]
}

#' @rdname tabulate_steps
resolve_recode_steps <- function(column_info) {
  column_info[
    !is.na(array),
    tabulate_steps(
      "recode",
      for_column = name,
      name_suffix = array,
      read_columns = lapply(
        name,
        \(encoded_name) column_info[encoded_column %in% encoded_name, name]
      ),
      changed_columns = as.list(name)
    )
  ]
}

#' @rdname tabulate_steps
resolve_append_steps <- function(column_info) {
  column_info[
    column_origin == "derived",
    tabulate_steps(
      "append",
      for_column = name,
      read_columns = as.list(name),
      changed_columns = lapply(derived_from, \(inputs) inputs[3L])
    )
  ]
}

#' Select the steps that materialize some columns
#'
#' @param steps A materialization steps table, from
#'   `resolve_materialization_steps()`.
#' @param columns The names of the columns read.
#'
#' @return The rows of `steps` that change `columns`, with their prerequisites,
#'   in the order of `steps`, so each follows its prerequisites. Steps that
#'   change only what a read returns are left out.
#' @keywords internal
select_steps_for <- function(steps, columns) {
  materializing <- steps[changes_output_only == FALSE]
  needed <- materializing[
    vapply(changed_columns, \(changed) any(changed %in% columns), logical(1)),
    step_name
  ]
  repeat {
    with_prerequisites <- materializing[
      step_name %in% needed,
      unlist(prerequisite_steps)
    ] |>
      union(x = needed)
    if (length(with_prerequisites) == length(needed)) {
      break
    }
    needed <- with_prerequisites
  }
  materializing[step_name %in% needed]
}

#' Emit the awk statements of one materialization step
#'
#' @param step One row of a materialization steps table.
#' @param column_info The column table the steps were computed from.
#'
#' @return The step's awk statements, as one string.
#' @keywords internal
emit_step <- function(step, column_info) {
  column <- column_info[step$for_column, on = "name"]
  switch(
    step$action,
    decode      = emit_decode_step(column),
    uppercase   = emit_uppercase_step(column),
    derive      = emit_derive_step(column, column_info),
    drop_prefix = emit_drop_prefix_step(column),
    recode      = emit_recode_step(column, column_info),
    append      = emit_append_step(column, column_info)
  )
}

#' Emit the awk statements of one action's materialization step
#'
#' @param column The column table's row for the step's `for_column`.
#' @param column_info The column table.
#'
#' @return The step's awk statements, as one string.
#' @keywords internal
emit_decode_step <- function(column) {
  # Adding the column's quotes to the set of delimiters drops them at the same
  # time
  delimiter <- if (isTRUE(column$quoted)) {
    paste0(column$delimiter, "|\\\"")
  } else {
    column$delimiter
  }
  sprintf(
    "split(%s, %s, \"%s\")",
    column$awk_reference,
    column$array,
    delimiter
  )
}

#' @rdname emit_decode_step
emit_uppercase_step <- function(column) {
  sprintf("%s = toupper(%s)", column$awk_reference, column$awk_reference)
}

#' @rdname emit_decode_step
emit_derive_step <- function(column, column_info) {
  inputs <- column_info[column$derived_from[[1]], on = "name"]
  unquoted_references <- inputs[
    ,
    data.table::fifelse(
      quoted,
      sprintf("substr(%s, 2, length(%s) - 2)", awk_reference, awk_reference),
      awk_reference
    )
  ]
  # Two inputs whose quoting differs, as a decoded allele's and a quoted
  # field's do, are compared without their quotes. The derived allele is
  # quoted only where allele1 and allele2 both are, so otherwise an allele is
  # copied without its quotes.
  compared_references <- if (inputs$quoted[1L] == inputs$quoted[3L]) {
    inputs$awk_reference
  } else {
    unquoted_references
  }
  copied_references <- if (column$quoted) {
    inputs$awk_reference
  } else {
    unquoted_references
  }
  sprintf(
    "if (%s == %s) {
  %s = %s
} else {
  %s = %s
}",
    compared_references[1],
    compared_references[3],
    column$awk_reference,
    copied_references[2],
    column$awk_reference,
    copied_references[1]
  )
}

#' @rdname emit_decode_step
emit_drop_prefix_step <- function(column) {
  prefix <- escape_extended_regex(column$dropped_prefix) |>
    escape_awk_regex_delimiter()
  quoted <- isTRUE(column$quoted)
  pattern <- sprintf(if (quoted) '^"%s' else "^%s", prefix)
  replacement <- if (quoted) '"\\""' else '""'
  # A substitution on $0 instead of $1 assigns no field, so awk does not need
  # to rebuild the record.
  if (isTRUE(column$field_index == 1L)) {
    return(sprintf("sub(/%s/, %s)", pattern, replacement))
  }
  sprintf("sub(/%s/, %s, %s)", pattern, replacement, column$awk_reference)
}

#' @rdname emit_decode_step
emit_recode_step <- function(column, column_info) {
  sprintf(
    "%s = %s OFS %s",
    column$awk_reference,
    column$awk_reference,
    column_info[encoded_column %in% column$name, awk_reference] |>
      paste(collapse = " OFS ")
  )
}

#' @rdname emit_decode_step
emit_append_step <- function(column, column_info) {
  known_reference <- column_info[
    column$derived_from[[1]][3L],
    awk_reference,
    on = "name"
  ]
  sprintf(
    "%s = %s OFS %s",
    known_reference,
    known_reference,
    column$awk_reference
  )
}

#' Emit the awk of a file's materialization steps
#'
#' Each test calls the steps that materialize the columns it reads, so a step
#' runs only on the records that reach such a test. A step a condition calls
#' is emitted as a memoized function, so a record runs it at most once however
#' many tests call it. Every record reaches the first test the program runs,
#' so the steps it reads run as statements ahead of the `if` instead of as
#' calls. Once a record passes, the output code runs every other step in
#' order: a call for a step emitted as a function, its statements otherwise.
#'
#' @param column_info The column table, or NULL where the file's columns are
#'   not yet detected.
#' @param steps The materialization steps of `column_info`.
#' @param called_step_names The names of the steps a condition calls.
#' @param leading_step_names The names of the steps run ahead of the `if`.
#'
#' @return A list with:
#'   - `functions`: the awk definition of each called step;
#'   - `leading_code`: the awk of each step run ahead of the `if`, in order;
#'   - `output_code`: the awk of every other step, in order.
#'   All are empty where the columns have no materialization steps.
#' @keywords internal
emit_materialization_steps <- function(
  column_info,
  steps = resolve_materialization_steps(column_info),
  called_step_names = NULL,
  leading_step_names = NULL
) {
  if (is.null(column_info)) {
    return(list(
      functions = character(),
      leading_code = character(),
      output_code = character()
    ))
  }
  statements <- vapply(
    seq_len(nrow(steps)),
    \(i) emit_step(steps[i], column_info),
    character(1)
  )
  is_called <- steps$step_name %in% called_step_names
  is_leading <- steps$step_name %in% leading_step_names
  list(
    functions = emit_memoized_step(
      steps$step_name[is_called],
      statements[is_called]
    ),
    leading_code = statements[is_leading],
    output_code = data.table::fifelse(
      is_called,
      paste0(steps$step_name, "()"),
      statements
    )[!is_leading]
  )
}

#' Emit a materialization step as a memoized awk function
#'
#' The function records the record number it last ran on in a variable named
#' for the step, suffixed with `_last_nr`, and returns at once on a record it
#' has run on. `NR` counts the records of every input file, so the memo holds
#' across the files a program reads. The function returns 1, so a test calls
#' it ahead of its own comparison with `&&`.
#'
#' @param step_names The steps' names.
#' @param statements The steps' awk statements.
#'
#' @return One awk function definition per step.
#' @keywords internal
emit_memoized_step <- function(step_names, statements) {
  sprintf(
    "function %s() {
  if (%s_last_nr == NR) return 1
  %s_last_nr = NR
  %s
  return 1
}",
    step_names,
    step_names,
    step_names,
    increase_indent(statements)
  )
}
