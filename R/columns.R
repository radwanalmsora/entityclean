# Data frame helper -----------------------------------------------------------

#' Clean several columns of a data frame at once
#'
#' Convenience wrapper that applies the appropriate cleaning function to
#' named columns of a data frame: [clean_company_names()], [clean_phone()],
#' [clean_address()], [format_postal_code()] and [clean_email()].
#'
#' @param data A data frame.
#' @param company,phone,address,postal_code,email Character vectors with the
#'   names of the columns to clean (or `NULL`).
#' @param country Name of a column that holds the country of each row (ISO
#'   code or name), or `NULL`.
#' @param default_country A single country used for rows where the country
#'   column is missing or empty, or for all rows when `country` is `NULL`.
#' @param phone_format Output format for phones, see [clean_phone()].
#' @param suffix Suffix for the new columns (default `"_clean"`).
#' @param overwrite Logical; replace the original columns instead of adding
#'   new ones.
#'
#' @return `data` with additional (or replaced) cleaned columns.
#' @export
#' @examples
#' df <- data.frame(
#'   name = c("acme, inc.", "SIEMENS AG"),
#'   tel = c("(415) 555-2671", "+49 30 123456"),
#'   zip = c("12345", "10115"),
#'   cc = c("US", "DE"),
#'   stringsAsFactors = FALSE
#' )
#' clean_columns(df, company = "name", phone = "tel", postal_code = "zip",
#'               country = "cc")
clean_columns <- function(data, company = NULL, phone = NULL, address = NULL,
                          postal_code = NULL, email = NULL, country = NULL,
                          default_country = NULL, phone_format = "e164",
                          suffix = "_clean", overwrite = FALSE) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  cols <- c(company, phone, address, postal_code, email, country)
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols)) {
    stop("Column(s) not found in `data`: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  n <- nrow(data)
  ctry <- NULL
  if (!is.null(country)) {
    ctry <- .as_chr(data[[country]])
    if (!is.null(default_country)) {
      ctry[is.na(ctry) | !nzchar(trimws(ctry))] <- default_country[1L]
    }
  } else if (!is.null(default_country)) {
    ctry <- rep(default_country[1L], n)
  }
  cc <- NULL
  if (!is.null(ctry)) {
    u <- unique(ctry[!is.na(ctry) & nzchar(trimws(ctry))])
    if (length(u)) cc <- u
  }
  target <- function(col) if (overwrite) col else paste0(col, suffix)

  for (col in company) {
    data[[target(col)]] <- clean_company_names(data[[col]], country = cc)
  }
  for (col in phone) {
    data[[target(col)]] <- clean_phone(data[[col]], country = ctry,
                                       format = phone_format)
  }
  for (col in address) {
    data[[target(col)]] <- clean_address(data[[col]], country = ctry)
  }
  for (col in postal_code) {
    if (is.null(ctry)) {
      stop("A `country` column or `default_country` is required to format postal codes.",
           call. = FALSE)
    }
    data[[target(col)]] <- format_postal_code(data[[col]], country = ctry)
  }
  for (col in email) {
    data[[target(col)]] <- clean_email(data[[col]])
  }
  data
}
