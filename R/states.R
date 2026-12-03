.BV_CANONICAL_STATES <- c(
  "Andaman & Nicobar Islands", "Andhra Pradesh", "Arunachal Pradesh", "Assam",
  "Bihar", "Chandigarh", "Chhattisgarh", "Dadra & Nagar Haveli & Daman & Diu",
  "Delhi", "Goa", "Gujarat", "Haryana", "Himachal Pradesh", "Jammu & Kashmir",
  "Jharkhand", "Karnataka", "Kerala", "Ladakh", "Lakshadweep", "Madhya Pradesh",
  "Maharashtra", "Manipur", "Meghalaya", "Mizoram", "Nagaland", "Odisha",
  "Puducherry", "Punjab", "Rajasthan", "Sikkim", "Tamil Nadu", "Telangana",
  "Tripura", "Uttar Pradesh", "Uttarakhand", "West Bengal"
)

.bv_state_key <- function(x) {
  x <- tolower(x)
  x <- gsub("&", "and", x, fixed = TRUE)
  x <- gsub("[^a-z0-9]+", " ", x)
  trimws(x)
}

.BV_STATE_ALIASES <- c(
  "orissa" = "Odisha",
  "pondicherry" = "Puducherry",
  "uttaranchal" = "Uttarakhand",
  "uttranchal" = "Uttarakhand",
  "chattisgarh" = "Chhattisgarh",
  "chattisgadh" = "Chhattisgarh",
  "chhatisgarh" = "Chhattisgarh",
  "telengana" = "Telangana",
  "nct of delhi" = "Delhi",
  "new delhi" = "Delhi",
  "jk" = "Jammu & Kashmir",
  "jammu" = "Jammu & Kashmir",
  "arunachalpradesh" = "Arunachal Pradesh",
  "A & N Islands" = "Andaman & Nicobar Islands",
  "andaman and nicobar islands" = "Andaman & Nicobar Islands",
  "andaman and nicobar" = "Andaman & Nicobar Islands",
  # pre-2020 NCVBDC reports have Dadra & Nagar Haveli and Daman & Diu as separate rows; both normalize to the merged UT
  "dadra and nagar haveli" = "Dadra & Nagar Haveli & Daman & Diu",
  "daman and diu" = "Dadra & Nagar Haveli & Daman & Diu",
  "dnhdd" = "Dadra & Nagar Haveli & Daman & Diu",
  "dadra nagar haveli daman and diu" = "Dadra & Nagar Haveli & Daman & Diu"
)

#' Standardise state and UT names to one spelling
#'
#' Reconciles spelling differences across member packages (e.g. some spell
#' "Dadra & Nagar Haveli & Daman & Diu" with "&", others with "and") plus
#' common abbreviations and misspellings. This is the join key every other
#' cross-survey function in bharatverse uses; it does not reuse any one
#' member package's internal alias table, since those disagree with each
#' other.
#'
#' @param x Character vector of state/UT names.
#' @return Character vector of the same length. Unmatched entries are
#'   returned unchanged, with a warning.
#' @export
#'
#' @examples
#' standardise_state(c("Orissa", "Dadra & Nagar Haveli and Daman & Diu"))
standardise_state <- function(x) {
  keys <- .bv_state_key(x)
  canon_keys <- .bv_state_key(.BV_CANONICAL_STATES)
  alias_keys <- .bv_state_key(names(.BV_STATE_ALIASES))

  out <- .BV_CANONICAL_STATES[match(keys, canon_keys)]
  unresolved <- is.na(out) & !is.na(x)
  out[unresolved] <- unname(.BV_STATE_ALIASES[match(keys[unresolved], alias_keys)])

  still_na <- is.na(out) & !is.na(x)
  if (any(still_na)) {
    cli::cli_warn(c(
      "!" = "Could not normalize state name{?s} {.val {unique(x[still_na])}}.",
      "i" = "Returning as-is."
    ))
    out[still_na] <- x[still_na]
  }
  out
}
