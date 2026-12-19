# Addresses ---------------------------------------------------------------------

.addr_dict <- function(lang) {
  switch(lang,
    en = list(
      types = c(street = "St", avenue = "Ave", boulevard = "Blvd", road = "Rd",
                drive = "Dr", lane = "Ln", court = "Ct", place = "Pl",
                square = "Sq", terrace = "Ter", parkway = "Pkwy",
                highway = "Hwy", circle = "Cir", trail = "Trl", alley = "Aly",
                expressway = "Expy", crescent = "Cres", plaza = "Plz",
                turnpike = "Tpke", route = "Rte"),
      dirs = c(north = "N", south = "S", east = "E", west = "W",
               northeast = "NE", northwest = "NW", southeast = "SE",
               southwest = "SW"),
      units = c(apartment = "Apt", suite = "Ste", floor = "Fl",
                building = "Bldg", room = "Rm", unit = "Unit")
    ),
    es = list(
      types = c(calle = "C/", avenida = "Av", plaza = "Pza", paseo = "Pso",
                carretera = "Ctra", camino = "Cno"),
      dirs = character(0), units = character(0)
    ),
    fr = list(
      types = c(avenue = "Av", boulevard = "Bd", chemin = "Ch",
                impasse = "Imp", place = "Pl", route = "Rte", allee = "All"),
      dirs = character(0), units = character(0)
    ),
    list(types = character(0), dirs = character(0), units = character(0))
  )
}

.addr_lang <- function(iso) {
  en <- c("US", "CA", "GB", "IE", "AU", "NZ", "ZA", "IN", "SG", "PH", "HK",
          "MY", "NG", "KE", "GH", "PK")
  out <- rep("en", length(iso))
  out[!is.na(iso) & !(iso %in% en)] <- "none"
  out[iso %in% c("DE", "AT", "CH", "LI")] <- "de"
  out[iso %in% c("ES", "MX", "AR", "CL", "CO", "PE", "VE")] <- "es"
  out[iso %in% c("FR", "LU", "MC")] <- "fr"
  out
}

.tit <- function(w) paste0(toupper(substring(w, 1L, 1L)), substring(w, 2L))

.apply_dict <- function(street, dict, mode) {
  tokens <- strsplit(street, " ", fixed = TRUE)[[1]]
  n <- length(tokens)
  if (n == 0L) return(street)
  base <- tolower(gsub("[.]+$", "", tokens))
  groups <- list(dict$types, dict$dirs, dict$units)
  if (mode == "abbreviate") {
    for (i in seq_len(n)) {
      b <- base[i]
      for (g in groups) {
        if (!length(g)) next
        if (b %in% names(g)) {
          tokens[i] <- g[[b]]
          break
        }
        sh <- tolower(g)
        if (b %in% sh) {
          tokens[i] <- g[[which(sh == b)[1L]]]
          break
        }
      }
    }
  } else {
    st <- tolower(dict$types)
    sd <- tolower(dict$dirs)
    su <- tolower(dict$units)
    ln <- c(names(dict$types), names(dict$dirs), names(dict$units))
    sn <- c(st, sd, su)
    for (i in seq_len(n)) {
      b <- base[i]
      prev <- if (i > 1L) base[i - 1L] else ""
      nxt <- if (i < n) base[i + 1L] else ""
      if (i > 1L && b %in% st &&
          (i == n || nxt %in% c(su, names(dict$units), sd, names(dict$dirs)) ||
           grepl("^[#0-9]", nxt))) {
        tokens[i] <- .tit(names(dict$types)[which(st == b)[1L]])
      } else if (b %in% sd &&
                 ((i == 1L && n > 1L) || grepl("^[0-9]", prev) ||
                  prev %in% c(st, names(dict$types)))) {
        tokens[i] <- .tit(names(dict$dirs)[which(sd == b)[1L]])
      } else if (i > 1L && i < n && b %in% su && !(b %in% names(dict$units))) {
        tokens[i] <- .tit(names(dict$units)[which(su == b)[1L]])
      }
    }
  }
  paste(tokens, collapse = " ")
}

.clean_address_one <- function(s, lang, abbr, case, strip_acc) {
  if (is.na(s)) return(NA_character_)
  s <- gsub("[\r\n]+", ", ", s)
  s <- .squish(.strip_invisible(s))
  if (strip_acc) s <- remove_accents(s)
  s <- gsub("[[:space:]]*,[[:space:]]*", ", ", s)
  s <- gsub("(,[[:space:]]*){2,}", ", ", s)
  s <- gsub("^[,;[:space:]]+|[,;[:space:]]+$", "", s)
  if (!nzchar(s)) return(NA_character_)
  if (case == "title") s <- .title_case(s)
  s <- gsub("(?i)\\b(?:p\\.?[[:space:]]*o\\.?[[:space:]]*box|post[[:space:]]+office[[:space:]]+box)\\b",
            "PO Box", s, perl = TRUE)
  pos <- regexpr(",", s, fixed = TRUE)[1L]
  if (pos > 0L) {
    street <- substr(s, 1L, pos - 1L)
    rest <- substr(s, pos, nchar(s))
  } else {
    street <- s
    rest <- ""
  }
  if (abbr != "keep") {
    if (lang == "de") {
      if (abbr == "abbreviate") {
        street <- gsub("(?i)stra(?:ss|\u00df)e\\b", "str.", street, perl = TRUE)
      } else {
        street <- gsub("(?i)str\\.(?![[:alpha:]])", "strasse", street, perl = TRUE)
      }
    } else if (lang != "none") {
      street <- .apply_dict(street, .addr_dict(lang), abbr)
    }
  }
  if (case == "title" && lang == "en" && nzchar(rest)) {
    rest <- gsub("\\b([A-Z][a-z])(?=[[:space:]]+[0-9]|[[:space:]]*$)", "\\U\\1",
                 rest, perl = TRUE)
  }
  s <- paste0(street, rest)
  s <- switch(case, upper = toupper(s), lower = tolower(s), s)
  .squish(s)
}

#' Clean and standardize street addresses
#'
#' Normalizes whitespace, line breaks and commas, fixes casing, standardizes
#' `PO Box`, and abbreviates (or expands) street types, directionals and unit
#' designators in the street line (the part before the first comma).
#'
#' @details
#' Dictionaries are available for English-speaking countries (`St`, `Ave`,
#' `Blvd`, `N`, `Apt`, `Ste`, ...), Spanish (`calle`, `avenida`, ...),
#' French, and German (`strasse` / `str.`). Other countries are only
#' normalized for whitespace, punctuation and case. When `country` is `NULL`
#' the English dictionary is used.
#'
#' Expanding abbreviations is conservative because abbreviations are
#' ambiguous (`St` can mean *Street* or *Saint*, `Dr` can mean *Drive* or
#' *Doctor*): a street type is only expanded when it is not the first word of
#' the street line and is followed by the end of the line, a unit or a
#' directional.
#'
#' Title casing is applied only to values that are entirely upper or lower
#' case; two-letter region codes after the first comma (for example `IL`)
#' are kept upper case.
#'
#' @param x A character vector of addresses (one line or multi-line).
#' @param country Optional country (ISO code or name), a single value or one
#'   per element of `x`. It selects the abbreviation dictionary.
#' @param abbreviations `"abbreviate"` (default), `"expand"` or `"keep"`.
#' @param case One of `"title"` (default), `"upper"`, `"lower"` or `"none"`.
#' @param strip_accents Logical; transliterate accented letters to ASCII.
#'
#' @return A character vector the same length as `x`.
#' @seealso [parse_address()], [format_postal_code()]
#' @export
#' @examples
#' clean_address("123 main street, springfield, il 62701", country = "US")
#' clean_address("456 OAK AVENUE APARTMENT 2B", country = "US")
#' clean_address("123 Main St", abbreviations = "expand")
#' clean_address("p.o. box 77, austin, tx 78701", country = "US")
clean_address <- function(x, country = NULL,
                          abbreviations = c("abbreviate", "expand", "keep"),
                          case = c("title", "upper", "lower", "none"),
                          strip_accents = FALSE) {
  abbreviations <- match.arg(abbreviations)
  case <- match.arg(case)
  x <- .as_chr(x)
  n <- length(x)
  iso <- .resolve_country(country, n)
  lang <- .addr_lang(iso)
  key <- paste(x, lang, sep = "\r")
  u <- !duplicated(key)
  res <- vapply(which(u), function(i) {
    .clean_address_one(x[i], lang[i], abbreviations, case, strip_accents)
  }, character(1))
  res[match(key, key[u])]
}

.unit_part <- "(?i)^(?:(?:apt|apartment|suite|ste|unit|flat|floor|fl|room|rm|bldg|building)\\.?[[:space:]]*#?[[:space:]]*[A-Za-z0-9-]+|#[[:space:]]*[A-Za-z0-9-]+)$"
.unit_tail <- "(?i)[[:space:]]+((?:apt|apartment|suite|ste|unit|flat|floor|fl|room|rm|bldg|building)\\.?[[:space:]]*#?[[:space:]]*[A-Za-z0-9-]+|#[[:space:]]*[A-Za-z0-9-]+)$"

.parse_address_one <- function(s, iso, tab) {
  na <- NA_character_
  res <- list(street = na, house_number = na, street_name = na, unit = na,
              city = na, region = na, postal_code = na, country = na)
  s <- .squish(gsub("[\r\n]+", ", ", s))
  parts <- trimws(strsplit(s, ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (!length(parts)) return(res)

  # country in the last part (3+ characters, to avoid mistaking US states)
  last <- parts[length(parts)]
  if (length(parts) > 1L && nchar(last) >= 3L) {
    ciso <- .iso2(last)
    if (!is.na(ciso)) {
      res$country <- ciso
      parts <- parts[-length(parts)]
      if (is.na(iso)) iso <- ciso
    }
  }
  if (is.na(res$country) && !is.na(iso)) res$country <- iso

  # postal code
  k_reg <- length(parts)
  found <- FALSE
  if (!is.na(iso)) {
    rx <- tab$postal_regex[match(iso, tab$iso2)]
    if (!is.na(rx) && nzchar(rx)) {
      core <- sub("\\$$", "", sub("^\\^", "", rx))
      pat <- paste0("(?<![[:alnum:]])(", core, ")(?![[:alnum:]])")
      lo <- if (length(parts) > 1L) 2L else 1L
      for (k in rev(seq(lo, length(parts)))) {
        m <- gregexpr(pat, toupper(parts[k]), perl = TRUE)[[1]]
        if (m[1L] == -1L) next
        st <- m[length(m)]
        ln <- attr(m, "match.length")[length(m)]
        if (length(parts) == 1L && st == 1L) next
        res$postal_code <- substr(parts[k], st, st + ln - 1L)
        parts[k] <- .squish(paste(substr(parts[k], 1L, st - 1L),
                                  substr(parts[k], st + ln, nchar(parts[k]))))
        k_reg <- k
        found <- TRUE
        break
      }
    }
  }

  # region (US / CA / AU style)
  if (!is.na(iso) && iso %in% c("US", "CA", "AU") &&
      (found || length(parts) > 1L)) {
    maxlen <- if (iso == "AU") 3L else 2L
    pr <- paste0("(?:^|[[:space:]])([A-Za-z]{2,", maxlen, "})$")
    mm <- regmatches(parts[k_reg], regexec(pr, parts[k_reg], perl = TRUE))[[1]]
    if (length(mm) >= 2L && (iso == "AU" || nchar(mm[2L]) == 2L) &&
        (k_reg > 1L || length(parts) == 1L)) {
      res$region <- toupper(mm[2L])
      parts[k_reg] <- .squish(sub(pr, "", parts[k_reg], perl = TRUE))
    }
  }
  parts <- parts[nzchar(parts)]
  if (!length(parts)) return(res)

  street <- parts[1L]
  rest <- parts[-1L]

  # unit: inside the street line or as a separate part
  um <- regmatches(street, regexec(.unit_tail, street, perl = TRUE))[[1]]
  if (length(um) >= 2L) {
    res$unit <- um[2L]
    street <- .squish(sub(.unit_tail, "", street, perl = TRUE))
  } else if (length(rest)) {
    isu <- grepl(.unit_part, rest, perl = TRUE)
    if (any(isu)) {
      res$unit <- rest[which(isu)[1L]]
      rest <- rest[-which(isu)[1L]]
    }
  }
  if (length(rest)) res$city <- rest[length(rest)]
  res$street <- street

  # house number
  if (grepl("(?i)^PO Box", street, perl = TRUE)) {
    res$street_name <- street
  } else {
    lead <- "^([0-9]+[A-Za-z]?(?:[-/][0-9]+[A-Za-z]?)?)[[:space:]]+(.+)$"
    trail <- "^(.+?)[[:space:]]+([0-9]+[A-Za-z]?(?:[-/][0-9]+[A-Za-z]?)?)$"
    ml <- regmatches(street, regexec(lead, street, perl = TRUE))[[1]]
    mt <- regmatches(street, regexec(trail, street, perl = TRUE))[[1]]
    if (length(ml) == 3L) {
      res$house_number <- ml[2L]
      res$street_name <- ml[3L]
    } else if (length(mt) == 3L) {
      res$house_number <- mt[3L]
      res$street_name <- mt[2L]
    } else {
      res$street_name <- street
    }
  }
  res
}

#' Parse addresses into components
#'
#' A best-effort, rule-based parser that splits comma-separated addresses
#' into street, house number, street name, unit, city, region, postal code
#' and country. It works well for typical `street, city, region postal,
#' country` layouts (US, Canada, UK, most of Europe). It is a heuristic:
#' always review results on important data.
#'
#' @details
#' The country is taken from `country` or, when the last comma-separated part
#' is a country name or ISO3 code, from the text. The postal code is located
#' with the country's postal pattern; region codes are extracted for the
#' `US`, `CA` and `AU`. The house number is read from the start of the street
#' line (US/UK style) or from its end (German/Dutch style).
#'
#' @param x A character vector of addresses.
#' @param country Optional default country, a single value or one per element.
#'
#' @return A data frame with columns `input`, `street`, `house_number`,
#'   `street_name`, `unit`, `city`, `region`, `postal_code` and `country`.
#'   Components that cannot be found are `NA`.
#' @seealso [clean_address()]
#' @export
#' @examples
#' parse_address("123 Main St, Springfield, IL 62701, USA")
#' parse_address("Hauptstrasse 5, 10115 Berlin, Germany")
#' parse_address("500 Oak Ave Apt 4B, Austin, TX 78701", country = "US")
parse_address <- function(x, country = NULL) {
  x <- .as_chr(x)
  n <- length(x)
  iso <- .resolve_country(country, n)
  tab <- .country_table()
  na <- rep(NA_character_, n)
  out <- data.frame(input = x, street = na, house_number = na,
                    street_name = na, unit = na, city = na, region = na,
                    postal_code = na, country = na, stringsAsFactors = FALSE)
  for (i in seq_len(n)) {
    if (is.na(x[i]) || !nzchar(trimws(x[i]))) next
    r <- .parse_address_one(x[i], iso[i], tab)
    for (f in names(r)) out[[f]][i] <- r[[f]]
  }
  out
}
