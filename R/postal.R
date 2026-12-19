# Postal codes ------------------------------------------------------------------

#' Validate postal codes
#'
#' Checks postal codes against the format used in each country. Countries
#' without a postal code system (or without a known pattern) return `NA`.
#'
#' @param x A character vector of postal codes.
#' @param country Country (ISO code or name): a single value or one value per
#'   element of `x`.
#'
#' @return A logical vector; `NA` where the country is unknown, has no postal
#'   code format in [country_metadata()], or `x` is missing.
#' @seealso [format_postal_code()]
#' @export
#' @examples
#' validate_postal_code(c("SW1A 1AA", "12345", "K1A 0B1", "1234"),
#'                      c("GB", "US", "CA", "DE"))
validate_postal_code <- function(x, country) {
  if (missing(country) || is.null(country)) {
    stop("`country` is required to validate postal codes.", call. = FALSE)
  }
  x <- .as_chr(x)
  n <- length(x)
  iso <- .resolve_country(country, n)
  tab <- .country_table()
  rx <- tab$postal_regex[match(iso, tab$iso2)]
  z <- toupper(.squish(x))
  out <- rep(NA, n)
  has <- !is.na(rx) & nzchar(rx) & !is.na(z)
  for (u in unique(iso[has])) {
    sel <- has & iso == u
    out[sel] <- grepl(rx[match(u, iso)], z[sel], perl = TRUE)
  }
  out
}

.format_postal_one <- function(z, iso) {
  if (is.na(z) || is.na(iso)) return(z)
  z0 <- gsub("[[:space:]]", "", z)
  d <- gsub("[^0-9]", "", z)
  nd <- nchar(d)
  switch(iso,
    GB = if (nchar(z0) >= 5L) {
      paste0(substr(z0, 1L, nchar(z0) - 3L), " ", substr(z0, nchar(z0) - 2L, nchar(z0)))
    } else z,
    CA = if (nchar(z0) == 6L) paste0(substr(z0, 1L, 3L), " ", substr(z0, 4L, 6L)) else z,
    NL = if (nchar(z0) == 6L) paste0(substr(z0, 1L, 4L), " ", substr(z0, 5L, 6L)) else z,
    IE = if (nchar(z0) == 7L) paste0(substr(z0, 1L, 3L), " ", substr(z0, 4L, 7L)) else z,
    PL = if (nd == 5L && z == d || grepl("^[0-9]{2}-?[0-9]{3}$", z)) {
      paste0(substr(d, 1L, 2L), "-", substr(d, 3L, 5L))
    } else z,
    PT = if (nd == 7L) paste0(substr(d, 1L, 4L), "-", substr(d, 5L, 7L)) else z,
    JP = if (nd == 7L) paste0(substr(d, 1L, 3L), "-", substr(d, 4L, 7L)) else z,
    BR = if (nd == 8L) paste0(substr(d, 1L, 5L), "-", substr(d, 6L, 8L)) else z,
    US = if (nd == 9L) paste0(substr(d, 1L, 5L), "-", substr(d, 6L, 9L)) else z,
    SE = , CZ = , SK = , GR = if (nd == 5L && nchar(z0) == 5L) {
      paste0(substr(d, 1L, 3L), " ", substr(d, 4L, 5L))
    } else z,
    z
  )
}

#' Format postal codes
#'
#' Upper-cases postal codes, normalizes whitespace and applies the standard
#' national layout for several countries (for example `SW1A 1AA` for `GB`,
#' `K1A 0B1` for `CA`, `1234 AB` for `NL`, `12-345` for `PL`, `12345-6789`
#' for `US` ZIP+4). Values that do not fit the layout are returned
#' upper-cased but otherwise unchanged.
#'
#' @inheritParams validate_postal_code
#' @param invalid What to do with codes that are not valid for the country:
#'   `"keep"` (default) or `"na"`. Countries without a known pattern are
#'   never set to `NA`.
#'
#' @return A character vector the same length as `x`.
#' @seealso [validate_postal_code()]
#' @export
#' @examples
#' format_postal_code(c("sw1a1aa", "k1a0b1", "1234ab", "123456789"),
#'                    c("GB", "CA", "NL", "US"))
format_postal_code <- function(x, country, invalid = c("keep", "na")) {
  invalid <- match.arg(invalid)
  if (missing(country) || is.null(country)) {
    stop("`country` is required to format postal codes.", call. = FALSE)
  }
  x <- .as_chr(x)
  n <- length(x)
  iso <- .resolve_country(country, n)
  z <- toupper(.squish(x))
  out <- vapply(seq_len(n), function(i) .format_postal_one(z[i], iso[i]), character(1))
  if (invalid == "na") {
    ok <- validate_postal_code(out, iso)
    out[!is.na(ok) & !ok] <- NA_character_
  }
  out
}
