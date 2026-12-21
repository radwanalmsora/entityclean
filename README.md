# entityclean

<!-- badges: start -->
[![R-CMD-check](https://github.com/radwanalmsora/entityclean/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/radwanalmsora/entityclean/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Clean, standardize, validate and parse messy business contact data for
**many countries** with **zero dependencies** (base R only).

| Area | Functions |
|------|-----------|
| Company names | `clean_company_names()`, `split_legal_form()`, `legal_forms()`, `company_key()`, `company_similarity()`, `group_companies()` |
| Phone numbers | `clean_phone()`, `phone_parse()`, `validate_phone()`, `phone_country()`, `extract_phones()` |
| Addresses | `clean_address()`, `parse_address()` |
| Postal codes | `validate_postal_code()`, `format_postal_code()` |
| E-mail | `clean_email()`, `validate_email()` |
| Helpers | `remove_accents()`, `country_code()`, `country_metadata()`, `clean_columns()` |

## Installation

```r
# install.packages("pak")
pak::pak("radwanalmsora/entityclean")
```

## Examples

```r
library(entityclean)

clean_company_names(c("  acme, inc. ", "SIEMENS AG", "BMW GmbH & Co. KG"))
#> "Acme Inc" "Siemens AG" "BMW GmbH & Co KG"

clean_phone(c("(415) 555-2671", "+44 (0)20 7946 0958"), country = "US")
#> "+14155552671" "+442079460958"

clean_address("123 main street, springfield, il 62701", country = "US")
#> "123 Main St, Springfield, IL 62701"

parse_address("Hauptstrasse 5, 10115 Berlin, Germany")

validate_postal_code(c("SW1A 1AA", "12345"), c("GB", "US"))

group_companies(c("Acme Inc", "ACME, Inc.", "Globex Corp"))
```

## Limitations (please read)

* Phone validation is **structural** (plausible length, North American
  numbering rules). It is not a replacement for libphonenumber.
* Address parsing is **heuristic** and works best for
  `street, city, region postal, country` layouts.
* Legal-form detection looks only at the end of the name.
* Country metadata covers a selected set of countries; contributions welcome.

## License

MIT
