#' Generate awk code that derives one allele from the other
#'
#' Sets the derived allele to whichever of allele1 and allele2 the known
#' allele is not.
#'
#' @param a1_reference Awk reference to allele1
#' @param a2_reference Awk reference to allele2
#' @param known_reference Awk reference to the allele the file carries
#' @param derived_reference Awk reference to the derived allele
#'
#' @return Awk code string
#' @keywords internal
derive_other_allele_code <- function(
  a1_reference,
  a2_reference,
  known_reference,
  derived_reference
) {
  sprintf(
    "if (%s == %s) {
  %s = %s
} else {
  %s = %s
}",
    a1_reference,
    known_reference,
    derived_reference,
    a2_reference,
    derived_reference,
    a1_reference
  )
}
