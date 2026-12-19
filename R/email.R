# E-mail addresses ----------------------------------------------------------------

.email_regex <- "^[a-z0-9.!#$%&'*+/=?^_`{|}~-]+@[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?(?:\\.[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?)+$"

.email_norm <- function(x) {
  y <- tolower(.squish(.strip_invisible(.as_chr(x))))
  y <- sub("^mailto:", "", y)
  has <- !is.na(y) & grepl("<[^<>[:space:]]+@[^<>[:space:]]+>", y)
  y[has] <- sub(".*<([^<>[:space:]]+@[^<>[:space:]]+)>.*", "\\1", y[has])
  y <- gsub("[[:space:]]", "", y)
  gsub("^[\"'<(\\[]+|[\"'>)\\].,;:]+$", "", y, perl = TRUE)
}

.email_ok <- function(y) {
  ok <- !is.na(y) & nchar(y) <= 254L & grepl(.email_regex, y, perl = TRUE)
  ok <- ok & !grepl("\\.\\.", y) & !grepl("^\\.|\\.@", y) &
    grepl("\\.[a-z]{2,}$", y)
  local <- sub("@.*$", "", y)
  ok & nchar(local) <= 64L
}

#' Clean and validate e-mail addresses
#'
#' `clean_email()` lower-cases addresses, removes whitespace, `mailto:`
#' prefixes, surrounding quotes or brackets, and extracts the address from
#' `Name <address>` strings. `validate_email()` checks the syntax.
#'
#' Validation is syntactic only (a practical subset of RFC 5322 with ASCII
#' domains); it does not check that the mailbox exists.
#'
#' @param x A character vector of e-mail addresses.
#' @param invalid For `clean_email()`: `"na"` (default) returns `NA` for
#'   addresses that are not valid, `"keep"` returns the cleaned text anyway.
#'
#' @return `clean_email()` returns a character vector, `validate_email()` a
#'   logical vector (`NA` for missing input).
#' @export
#' @examples
#' clean_email(c("  John.Doe@Example.COM ", "Name <foo@bar.com>", "bad@"))
#' validate_email(c("a@b.co", "bad@", "x@y"))
clean_email <- function(x, invalid = c("na", "keep")) {
  invalid <- match.arg(invalid)
  y <- .email_norm(x)
  if (invalid == "na") y[!.email_ok(y)] <- NA_character_
  y
}

#' @rdname clean_email
#' @export
validate_email <- function(x) {
  x <- .as_chr(x)
  ifelse(is.na(x), NA, .email_ok(.email_norm(x)))
}
