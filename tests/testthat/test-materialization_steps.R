test_that("a recode follows the prefix drops of its decoded columns", {
  finterface <- local_file_interface(dt = make_decoded_chr_stats())
  expect_equal(
    resolve_materialization_steps(finterface$column_info),
    data.table::data.table(
      step_name = c(
        "decode_encoded1",
        "uppercase_ref",
        "uppercase_alt",
        "drop_prefix_chr",
        "recode_encoded1"
      ),
      action = c("decode", "uppercase", "uppercase", "drop_prefix", "recode"),
      for_column = c("MarkerName", "ref", "alt", "chr", "MarkerName"),
      changed_columns = list(
        c("chr", "pos"),
        "ref",
        "alt",
        "chr",
        "MarkerName"
      ),
      prerequisite_steps = list(
        character(0),
        character(0),
        character(0),
        "decode_encoded1",
        c("decode_encoded1", "drop_prefix_chr")
      ),
      changes_output_only = c(FALSE, FALSE, FALSE, TRUE, TRUE)
    )
  )
})

test_that("a derived allele follows the upper-casing of its inputs", {
  finterface <- local_file_interface(dt = make_effect_allele_pair_stats())
  expect_equal(
    resolve_materialization_steps(finterface$column_info),
    data.table::data.table(
      step_name = c(
        "decode_encoded1",
        "uppercase_allele1",
        "uppercase_allele2",
        "uppercase_alt",
        "derive_ref",
        "recode_encoded1",
        "append_ref"
      ),
      action = c(
        "decode",
        "uppercase",
        "uppercase",
        "uppercase",
        "derive",
        "recode",
        "append"
      ),
      for_column = c(
        "SNPAlleles",
        "allele1",
        "allele2",
        "alt",
        "ref",
        "SNPAlleles",
        "ref"
      ),
      changed_columns = list(
        c("allele1", "allele2"),
        "allele1",
        "allele2",
        "alt",
        "ref",
        "SNPAlleles",
        "alt"
      ),
      prerequisite_steps = list(
        character(0),
        "decode_encoded1",
        "decode_encoded1",
        character(0),
        c(
          "decode_encoded1",
          "uppercase_allele1",
          "uppercase_allele2",
          "uppercase_alt"
        ),
        c("decode_encoded1", "uppercase_allele1", "uppercase_allele2"),
        "derive_ref"
      ),
      changes_output_only = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)
    )
  )
})

test_that("select_steps_for returns the steps a column needs, in order", {
  finterface <- local_file_interface(dt = make_effect_allele_pair_stats())
  steps <- resolve_materialization_steps(finterface$column_info)
  expect_equal(
    select_steps_for(steps, "ref")$step_name,
    c(
      "decode_encoded1",
      "uppercase_allele1",
      "uppercase_allele2",
      "uppercase_alt",
      "derive_ref"
    )
  )
  expect_equal(select_steps_for(steps, "alt")$step_name, "uppercase_alt")

  two_encoded_steps <- local_file_interface(
    filename = "two_encoded.csv",
    dt = data.table::data.table(
      MarkerName = c("1:100", "1:200"),
      SNPAlleles = c("A/G", "C/T"),
      SNPEffectAllele = c("G", "C"),
      pval = c(0.1, 0.2)
    )
  )$column_info |>
    resolve_materialization_steps()
  expect_equal(
    select_steps_for(two_encoded_steps, "chr")$step_name,
    "decode_encoded1"
  )
})
