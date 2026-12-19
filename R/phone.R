# Phone numbers -----------------------------------------------------------------

.intl_prefix <- c(US = "011", CA = "011", AU = "0011", JP = "010", RU = "810")

.digits_ascii <- function(x) {
  x <- chartr("\u0660\u0661\u0662\u0663\u0664\u0665\u0666\u0667\u0668\u0669", "0123456789", x)
  x <- chartr("\u06f0\u06f1\u06f2\u06f3\u06f4\u06f5\u06f6\u06f7\u06f8\u06f9", "0123456789", x)
  x <- chartr("\uff10\uff11\uff12\uff13\uff14\uff15\uff16\uff17\uff18\uff19", "0123456789", x)
  chartr("\uff0b", "+", x)
}

.parse_phone_one <- function(s, region, tab) {
  bad <- function(reason, iso = NA_character_, cc = NA_integer_,
                  nsn = NA_character_, ext = NA_character_) {
    list(country = iso, calling_code = cc, national_number = nsn,
         extension = ext, valid = FALSE, reason = reason)
  }
  if (is.na(s) || !nzchar(trimws(s))) return(bad("empty input"))
  s <- .digits_ascii(.strip_invisible(s))
  s <- gsub("(?i)^\\s*(?:tel|telephone|phone|mobile|mob|cell|fax|ph|t|m|p|f)\\s*[:.]\\s*",
            "", s, perl = TRUE)
  ext <- NA_character_
  ext_pat <- "(?i)[\\s,;]*(?:ext\\.?|extn\\.?|extension|x|#)[\\s.:]*([0-9]{1,6})\\s*$"
  m <- regmatches(s, regexec(ext_pat, s, perl = TRUE))[[1]]
  if (length(m) >= 2L) {
    ext <- m[2L]
    s <- sub(ext_pat, "", s, perl = TRUE)
  }
  s <- gsub("\\(0\\)", "", s)
  if (grepl("[[:alpha:]]", s)) return(bad("contains letters", ext = ext))
  if (grepl("[^0-9\\s()+./\\-]", s, perl = TRUE)) {
    return(bad("contains unexpected characters", ext = ext))
  }
  intl <- grepl("^\\s*\\+", s)
  digits <- gsub("[^0-9]", "", s)
  if (!nzchar(digits)) return(bad("no digits", ext = ext))

  if (!intl) {
    pref <- if (!is.na(region) && region %in% names(.intl_prefix)) {
      .intl_prefix[[region]]
    } else {
      "00"
    }
    if (startsWith(digits, pref) && nchar(digits) > nchar(pref) + 3L) {
      intl <- TRUE
      digits <- substring(digits, nchar(pref) + 1L)
    } else if (startsWith(digits, "00") && nchar(digits) > 5L) {
      intl <- TRUE
      digits <- substring(digits, 3L)
    }
  }

  if (intl) {
    ccs <- as.character(tab$calling_code)
    hit <- NA_integer_
    clen <- 0L
    for (len in 1:3) {
      p <- substr(digits, 1L, len)
      idx <- which(ccs == p)
      if (length(idx)) {
        hit <- if (!is.na(region) && region %in% tab$iso2[idx]) {
          match(region, tab$iso2)
        } else {
          idx[1L]
        }
        clen <- len
        break
      }
    }
    if (is.na(hit)) return(bad("unknown calling code", ext = ext))
    r <- tab[hit, ]
    nsn <- substring(digits, clen + 1L)
    if (nzchar(r$trunk_prefix) && nchar(nsn) > r$nsn_max &&
        startsWith(nsn, r$trunk_prefix)) {
      nsn <- substring(nsn, nchar(r$trunk_prefix) + 1L)
    }
  } else {
    if (is.na(region)) {
      return(bad("country required for national numbers", ext = ext))
    }
    r <- tab[match(region, tab$iso2), ]
    cc <- as.character(r$calling_code)
    tr <- r$trunk_prefix
    cands <- character(0)
    if (nzchar(tr) && startsWith(digits, tr)) {
      cands <- c(cands, substring(digits, nchar(tr) + 1L))
    }
    cands <- c(cands, digits)
    if (startsWith(digits, cc)) cands <- c(cands, substring(digits, nchar(cc) + 1L))
    ok <- nchar(cands) >= r$nsn_min & nchar(cands) <= r$nsn_max
    nsn <- if (any(ok)) cands[which(ok)[1L]] else cands[1L]
  }

  len <- nchar(nsn)
  valid <- len >= r$nsn_min && len <= r$nsn_max
  reason <- if (valid) "ok" else if (len < r$nsn_min) "too short" else "too long"
  if (valid && r$iso2 %in% c("US", "CA") &&
      !grepl("^[2-9][0-9]{2}[2-9][0-9]{6}$", nsn)) {
    valid <- FALSE
    reason <- "invalid NANP number structure"
  }
  if (valid && grepl("^([0-9])\\1+$", nsn, perl = TRUE)) {
    valid <- FALSE
    reason <- "repeated digits"
  }
  list(country = r$iso2, calling_code = r$calling_code, national_number = nsn,
       extension = ext, valid = valid, reason = reason)
}

.split_sizes <- function(nsn, sizes) {
  pos <- cumsum(c(0L, as.integer(sizes)))
  parts <- substring(nsn, pos[-length(pos)] + 1L, pos[-1L])
  paste(parts[nzchar(parts)], collapse = " ")
}

.group_nsn <- function(nsn, iso) {
  n <- nchar(nsn)
  sizes <- NULL
  if (iso == "FR" && n == 9L) {
    sizes <- c(1, 2, 2, 2, 2)
  } else if (iso == "GB" && n == 10L) {
    sizes <- if (substr(nsn, 1L, 1L) == "2") c(2, 4, 4) else c(4, 6)
  } else if (iso == "IN" && n == 10L) {
    sizes <- c(5, 5)
  } else if (iso == "AU" && n == 9L) {
    sizes <- if (substr(nsn, 1L, 1L) == "4") c(3, 3, 3) else c(1, 4, 4)
  } else if (iso == "BR" && n == 11L) {
    sizes <- c(2, 5, 4)
  } else if (iso == "BR" && n == 10L) {
    sizes <- c(2, 4, 4)
  } else if (iso == "CN" && n == 11L) {
    sizes <- c(3, 4, 4)
  } else if (iso == "JP" && n == 9L) {
    sizes <- c(1, 4, 4)
  } else if (iso == "JP" && n == 10L) {
    sizes <- c(2, 4, 4)
  } else if (iso == "RU" && n == 10L) {
    sizes <- c(3, 3, 2, 2)
  } else if (iso == "MX" && n == 10L) {
    sizes <- c(2, 4, 4)
  }
  if (is.null(sizes)) {
    sizes <- switch(as.character(min(n, 13L)),
      "4" = 4, "5" = c(2, 3), "6" = c(3, 3), "7" = c(3, 4), "8" = c(4, 4),
      "9" = c(3, 3, 3), "10" = c(3, 3, 4), "11" = c(3, 4, 4),
      "12" = c(4, 4, 4), rep(4, ceiling(n / 4))
    )
    if (n < 4L) sizes <- n
  }
  .split_sizes(nsn, sizes)
}

.format_phone <- function(nsn, iso, cc, trunk, style) {
  if (iso %in% c("US", "CA")) {
    a <- substr(nsn, 1L, 3L)
    b <- substr(nsn, 4L, 6L)
    d <- substr(nsn, 7L, 10L)
    return(if (style == "national") {
      sprintf("(%s) %s-%s", a, b, d)
    } else {
      sprintf("+1 %s-%s-%s", a, b, d)
    })
  }
  g <- .group_nsn(nsn, iso)
  if (style == "national") {
    sep <- if (trunk %in% c("", "0")) "" else " "
    paste0(trunk, sep, g)
  } else {
    paste0("+", cc, " ", g)
  }
}

#' Parse phone numbers
#'
#' Parses phone numbers written in many styles (with or without country
#' code, spaces, dots, dashes, brackets, extensions, Arabic-Indic or
#' full-width digits) and returns the components together with several
#' standard formats and a validity flag.
#'
#' @details
#' Validation is *structural*: the national number must have a plausible
#' length for the country, and numbers of the North American Numbering Plan
#' (`US`, `CA`) must have a valid area code and exchange. The package does
#' not contain the full numbering plans of all countries, so a number marked
#' valid is plausible but not guaranteed to be assigned or reachable. For
#' strict validation of a specific line type use a dedicated library such as
#' Google's libphonenumber.
#'
#' Numbers that start with `+` or an international call prefix (`00`, or
#' `011` for `US`/`CA`, `0011` for `AU`, `010` for `JP`, `810` for `RU`) are
#' treated as international; all other numbers require `country`. Where
#' several countries share a calling code (such as `+1`), the `country`
#' argument is used to resolve the country; otherwise the first country in
#' [country_metadata()] is used.
#'
#' @param x A character vector of phone numbers.
#' @param country Default country (ISO code or name) for national numbers:
#'   either a single value or a vector with one value per element of `x`.
#'
#' @return A data frame with one row per element of `x` and the columns
#'   `input`, `country` (ISO2), `calling_code`, `national_number`,
#'   `extension`, `valid`, `reason`, `e164`, `international`, `national` and
#'   `rfc3966`. Formatted columns are `NA` for invalid numbers.
#' @seealso [clean_phone()], [validate_phone()], [extract_phones()]
#' @export
#' @examples
#' phone_parse(c("(415) 555-2671", "+44 (0)20 7946 0958 ext. 12"), country = "US")
phone_parse <- function(x, country = NULL) {
  x <- .as_chr(x)
  n <- length(x)
  region <- .resolve_country(country, n)
  tab <- .country_table()
  key <- paste(x, region, sep = "\r")
  first <- !duplicated(key)
  idx <- which(first)
  res <- lapply(idx, function(i) .parse_phone_one(x[i], region[i], tab))
  m <- match(key, key[first])
  pick <- function(f, type) vapply(res, function(r) r[[f]], type)[m]
  iso <- pick("country", character(1))
  cc <- pick("calling_code", integer(1))
  nsn <- pick("national_number", character(1))
  ext <- pick("extension", character(1))
  valid <- pick("valid", logical(1))
  reason <- pick("reason", character(1))

  fmt <- function(style) {
    vapply(seq_len(n), function(i) {
      if (!isTRUE(valid[i])) return(NA_character_)
      r <- tab[match(iso[i], tab$iso2), ]
      f <- .format_phone(nsn[i], iso[i], cc[i], r$trunk_prefix, style)
      if (!is.na(ext[i])) f <- paste0(f, " ext. ", ext[i])
      f
    }, character(1))
  }
  e164 <- rep(NA_character_, n)
  rfc <- rep(NA_character_, n)
  ok <- which(valid)
  if (length(ok)) {
    e164[ok] <- paste0("+", cc[ok], nsn[ok])
    rfc[ok] <- paste0("tel:+", cc[ok], nsn[ok],
                      ifelse(is.na(ext[ok]), "", paste0(";ext=", ext[ok])))
  }
  data.frame(
    input = x, country = iso, calling_code = cc, national_number = nsn,
    extension = ext, valid = valid, reason = reason, e164 = e164,
    international = fmt("international"), national = fmt("national"),
    rfc3966 = rfc, stringsAsFactors = FALSE
  )
}

#' Clean and standardize phone numbers
#'
#' Parses phone numbers with [phone_parse()] and returns them in one
#' consistent format. Invalid numbers become `NA` (or are kept as typed).
#'
#' @inheritParams phone_parse
#' @param format Output format: `"e164"` (default, for example
#'   `+14155552671`), `"international"`, `"national"` or `"rfc3966"`.
#' @param invalid What to return for invalid numbers: `"na"` (default) or
#'   `"keep"` (the original text with whitespace normalized).
#'
#' @return A character vector the same length as `x`.
#' @seealso [phone_parse()], [validate_phone()]
#' @export
#' @examples
#' x <- c("(415) 555-2671", "+44 20 7946 0958", "123", NA)
#' clean_phone(x, country = "US")
#' clean_phone(x, country = "US", format = "international")
#' clean_phone("01 23 45 67 89", country = "FR", format = "national")
clean_phone <- function(x, country = NULL,
                        format = c("e164", "international", "national", "rfc3966"),
                        invalid = c("na", "keep")) {
  format <- match.arg(format)
  invalid <- match.arg(invalid)
  x <- .as_chr(x)
  p <- phone_parse(x, country)
  out <- switch(format,
    e164 = p$e164, international = p$international,
    national = p$national, rfc3966 = p$rfc3966
  )
  if (invalid == "keep") {
    bad <- !p$valid & !is.na(x)
    out[bad] <- .squish(x[bad])
  }
  out
}

#' Validate phone numbers
#'
#' @inheritParams phone_parse
#' @return A logical vector (`NA` for missing input). See [phone_parse()]
#'   for what validation means.
#' @export
#' @examples
#' validate_phone(c("+14155552671", "12345", NA), country = "US")
validate_phone <- function(x, country = NULL) {
  x <- .as_chr(x)
  p <- phone_parse(x, country)
  ifelse(is.na(x), NA, p$valid)
}

#' Detect the country of phone numbers
#'
#' Returns the ISO2 country resolved from the calling code (for international
#' numbers) or from `country` (for national numbers).
#'
#' @inheritParams phone_parse
#' @return A character vector of ISO2 codes (`NA` when it cannot be resolved).
#' @export
#' @examples
#' phone_country(c("+49 30 123456", "+966 50 123 4567"))
phone_country <- function(x, country = NULL) {
  phone_parse(x, country)$country
}

#' Extract phone numbers from free text
#'
#' Finds phone number candidates in free text and returns the valid ones in
#' E.164 format. Date-like strings are ignored. Extraction is heuristic;
#' always review results on important data.
#'
#' @param text A character vector of free text.
#' @inheritParams phone_parse
#'
#' @return A list the same length as `text`; each element is a character
#'   vector of unique E.164 numbers found in that text.
#' @export
#' @examples
#' extract_phones("Call +1 415 555 2671 or 020 7946 0958 today", country = "GB")
extract_phones <- function(text, country = NULL) {
  text <- .as_chr(text)
  n <- length(text)
  region <- .resolve_country(country, n)
  pat <- "(?<![0-9])\\+?\\(?[0-9][0-9() .\\-]{5,20}[0-9]"
  date_pat <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}|^[0-9]{1,2}[./-][0-9]{1,2}[./-][0-9]{2,4}$"
  lapply(seq_len(n), function(i) {
    if (is.na(text[i])) return(character(0))
    cand <- regmatches(text[i], gregexpr(pat, text[i], perl = TRUE))[[1]]
    cand <- trimws(cand)
    cand <- cand[!grepl(date_pat, cand, perl = TRUE)]
    if (!length(cand)) return(character(0))
    p <- phone_parse(cand, country = if (is.na(region[i])) NULL else region[i])
    out <- p$e164[p$valid]
    unique(out[!is.na(out)])
  })
}
