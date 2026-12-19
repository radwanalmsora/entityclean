#' entityclean: Clean Company Names, Phone Numbers, and Addresses
#'
#' Tools to clean, standardize, validate and parse messy business contact
#' data for many countries, using only base R.
#'
#' @section Company names:
#' [clean_company_names()], [split_legal_form()], [legal_forms()],
#' [company_key()], [company_similarity()], [group_companies()]
#'
#' @section Phone numbers:
#' [clean_phone()], [phone_parse()], [validate_phone()], [phone_country()],
#' [extract_phones()]
#'
#' @section Addresses and postal codes:
#' [clean_address()], [parse_address()], [validate_postal_code()],
#' [format_postal_code()]
#'
#' @section E-mail and helpers:
#' [clean_email()], [validate_email()], [remove_accents()],
#' [country_code()], [country_metadata()], [clean_columns()]
#'
#' @keywords internal
"_PACKAGE"

#' @importFrom utils adist
NULL
