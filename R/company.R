# Company names ----------------------------------------------------------------
# Format: canonical form | countries (comma separated, XX = any) | variants
# Variants are written in "plain" form: lower case, no accents, no dots.

.legal_lines <- c(
  "Inc|US,CA|inc;incorporated",
  "Corp|US,CA|corp;corporation",
  "LLC|US,AE|llc;l l c;limited liability company",
  "LLP|US,GB,IN,CA|llp;limited liability partnership",
  "LP|US,CA|lp;limited partnership",
  "PLLC|US|pllc",
  "Co|XX|co;company",
  "Ltd|XX|ltd;limited",
  "Co Ltd|XX|co ltd;company limited;co limited",
  "PLC|GB,IE,NG,KE|plc;public limited company",
  "Pty Ltd|AU,ZA|pty ltd;pty limited;proprietary limited",
  "Pvt Ltd|IN,PK|pvt ltd;pvt limited;private limited",
  "Pte Ltd|SG|pte ltd;pte limited",
  "Sdn Bhd|MY|sdn bhd;sdn berhad",
  "Bhd|MY|bhd;berhad",
  "GmbH|DE,AT,CH|gmbh;g m b h;gesellschaft mit beschrankter haftung",
  "GmbH & Co KG|DE,AT|gmbh co kg;gmbh und co kg;gmbh and co kg",
  "AG|DE,AT,CH|ag;a g;aktiengesellschaft",
  "KG|DE,AT|kg;kommanditgesellschaft",
  "UG|DE|ug;ug haftungsbeschrankt",
  "eG|DE,AT|eg;eingetragene genossenschaft",
  "eV|DE|ev;eingetragener verein",
  "SE|DE,AT,FR,NL,IT,SE,FI,DK|se;societas europaea",
  "SA|FR,BE,CH,LU,ES,PT,AR,CL,CO,PE,BR,MX,PL,RO,GR,MA,DZ,TN,LB|sa;s a;societe anonyme;sociedad anonima;sociedade anonima",
  "SARL|FR,LU,BE,MA,DZ,TN,LB|sarl;societe a responsabilite limitee",
  "SAS|FR,CO|sas;s a s;societe par actions simplifiee",
  "SASU|FR|sasu",
  "SNC|FR,IT|snc",
  "SL|ES|sl;sociedad limitada;slu",
  "SRL|IT,RO,BE,AR|srl;s r l;societa a responsabilita limitata",
  "SpA|IT,CL|spa;s p a;societa per azioni",
  "NV|NL,BE|nv;n v;naamloze vennootschap",
  "BV|NL|bv;b v;besloten vennootschap",
  "VOF|NL|vof",
  "AB|SE|ab;aktiebolag",
  "AS|NO,DK,EE,TR,CZ,SK|as;aksjeselskap;aktieselskab;anonim sirketi",
  "ASA|NO|asa",
  "ApS|DK|aps",
  "Oy|FI|oy",
  "Oyj|FI|oyj",
  "Kft|HU|kft",
  "Zrt|HU|zrt",
  "s.r.o.|CZ,SK|sro;spol s ro",
  "Sp. z o.o.|PL|sp z oo;spolka z ograniczona odpowiedzialnoscia",
  "OOO|RU|ooo",
  "PAO|RU|pao;oao",
  "AO|RU|ao",
  "JSC|XX|jsc;joint stock company",
  "PJSC|AE,SA,QA,KW,OM,RU,UA|pjsc;public joint stock company",
  "KK|JP|kk;kabushiki kaisha;kabushiki gaisha",
  "GK|JP|gk;godo kaisha",
  "Ltda|BR,CO,PT,CL|ltda;limitada",
  "SA de CV|MX|sa de cv;s a de c v",
  "S de RL de CV|MX|s de rl de cv",
  "S de RL|MX|s de rl",
  "SAPI de CV|MX|sapi de cv",
  "Tbk|ID|tbk",
  "FZE|AE|fze",
  "FZCO|AE|fzco",
  "WLL|AE,BH,KW,QA|wll",
  "Ltd Sti|TR|ltd sti;limited sirketi;ltd sirketi"
)

.legal_forms_table <- function() {
  parts <- strsplit(.legal_lines, "|", fixed = TRUE)
  rows <- lapply(parts, function(p) {
    data.frame(
      canonical = p[1], country = p[2],
      variant = strsplit(p[3], ";", fixed = TRUE)[[1]],
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Legal forms known to entityclean
#'
#' Returns the built-in table of company legal forms (suffixes such as `Inc`,
#' `GmbH`, `Ltd`, `SARL`, `Pty Ltd`, `KK`, ...) used to detect, standardize
#' and remove legal forms from company names.
#'
#' @param country Optional character vector of countries (ISO codes or
#'   names). When supplied, only legal forms used in those countries and
#'   internationally used forms (`XX`) are returned.
#'
#' @return A data frame with columns `canonical` (the standard spelling),
#'   `country` (comma separated ISO codes, `XX` = international) and
#'   `variant` (the normalized variant that is matched, lower case, no dots).
#' @export
#' @examples
#' head(legal_forms())
#' unique(legal_forms("DE")$canonical)
legal_forms <- function(country = NULL) {
  tab <- .legal_forms_table()
  if (!is.null(country)) {
    iso <- .iso2(country)
    iso <- iso[!is.na(iso)]
    keep <- vapply(
      strsplit(tab$country, ",", fixed = TRUE),
      function(cc) any(cc %in% c("XX", iso)),
      logical(1)
    )
    tab <- tab[keep, , drop = FALSE]
  }
  rownames(tab) <- NULL
  tab
}

# Split trailing legal form from names. `x` must be a squished character
# vector. Returns list(name, form).
.split_legal_vec <- function(x, tab) {
  lookup <- tab$canonical
  names(lookup) <- tab$variant
  lookup <- lookup[!duplicated(names(lookup))]
  name <- x
  form <- rep(NA_character_, length(x))
  for (i in seq_along(x)) {
    s <- x[i]
    if (is.na(s) || !nzchar(s)) next
    s2 <- gsub("([,;])(?=[^[:space:]])", "\\1 ", s, perl = TRUE)
    tokens <- strsplit(s2, " ", fixed = TRUE)[[1]]
    n <- length(tokens)
    if (n < 2L) next
    for (k in rev(seq_len(min(4L, n - 1L)))) {
      cand <- .plain(paste(tokens[(n - k + 1L):n], collapse = " "))
      if (nzchar(cand) && cand %in% names(lookup)) {
        nm <- paste(tokens[seq_len(n - k)], collapse = " ")
        nm <- gsub("[[:space:],;:/&+-]+$", "", nm)
        if (!nzchar(nm)) next
        name[i] <- nm
        form[i] <- lookup[[cand]]
        break
      }
    }
  }
  list(name = name, form = form)
}

# Basic cleanup of a company string
.clean_basic <- function(x) {
  x <- .squish(.strip_invisible(x))
  x <- gsub("^[\"'`\u201c\u201d\u2018\u2019]+|[\"'`\u201c\u201d\u2018\u2019]+$", "", x)
  x <- gsub("[[:space:]]+([,;])", "\\1", x)
  x <- gsub("([,;])(?=[^[:space:]])", "\\1 ", x, perl = TRUE)
  x <- gsub("^[\\s,;:|/\\\\-]+|[\\s,;:|/\\\\-]+$", "", x, perl = TRUE)
  .squish(x)
}

#' Clean and standardize company names
#'
#' Normalizes whitespace and punctuation, fixes casing, and detects the
#' trailing legal form (`Inc.`, `INCORPORATED`, `GmbH`, `S.A.`, `Co., Ltd.`,
#' ...), which can be kept, rewritten in a standard spelling, or removed.
#'
#' @details
#' Case conversion with `case = "title"` is applied only to values that are
#' entirely upper case or entirely lower case. Mixed-case values such as
#' `"McDonald's"` or `"iPhone Store"` are assumed to be spelled intentionally
#' and are left untouched. Acronyms in all-caps strings (for example `"IBM
#' CORP"`) are converted to `"Ibm Corp"`; use `case = "none"` or
#' `case = "upper"` if that is not wanted.
#'
#' Only a legal form at the end of the name is detected, up to four words
#' long (for example `"GmbH & Co. KG"` or `"S.A. de C.V."`). A legal form is
#' only removed when at least one word of the name remains.
#'
#' @param x A character vector of company names.
#' @param case One of `"title"` (default), `"upper"`, `"lower"` or `"none"`.
#' @param legal_form What to do with the legal form: `"standardize"`
#'   (default) rewrites it in its canonical spelling, `"remove"` drops it and
#'   `"keep"` leaves it exactly as written (only the case option applies).
#' @param country Optional country (ISO code or name) or vector of
#'   countries. When supplied only legal forms of those countries and
#'   international forms are recognised, which reduces false positives.
#' @param strip_accents Logical; transliterate accented letters to ASCII.
#' @param ampersand One of `"keep"` (default), `"and"` (replace `&` by
#'   `and`) or `"symbol"` (replace `and` by `&`).
#'
#' @return A character vector the same length as `x`.
#' @seealso [split_legal_form()], [company_key()], [group_companies()]
#' @export
#' @examples
#' x <- c("  acme, inc. ", "SIEMENS AG", "Microsoft Corporation",
#'        "BMW GmbH & Co. KG", NA)
#' clean_company_names(x)
#' clean_company_names(x, legal_form = "remove")
#' clean_company_names(x, case = "upper")
clean_company_names <- function(x,
                                case = c("title", "upper", "lower", "none"),
                                legal_form = c("standardize", "remove", "keep"),
                                country = NULL,
                                strip_accents = FALSE,
                                ampersand = c("keep", "and", "symbol")) {
  case <- match.arg(case)
  legal_form <- match.arg(legal_form)
  ampersand <- match.arg(ampersand)
  tab <- legal_forms(country)
  .apply_unique(x, function(u) {
    y <- .clean_basic(u)
    if (strip_accents) y <- remove_accents(y)
    if (ampersand == "and") {
      y <- gsub("[[:space:]]*&[[:space:]]*", " and ", y)
    } else if (ampersand == "symbol") {
      y <- gsub("[[:space:]]+and[[:space:]]+", " & ", y, ignore.case = TRUE)
    }
    y <- .squish(y)
    if (legal_form == "keep") return(.apply_case(y, case))
    sp <- .split_legal_vec(y, tab)
    name <- sp$name
    form <- sp$form
    if (legal_form == "remove") {
      nm <- switch(case,
        title = ifelse(.is_single_case(y), .title_force(name), name),
        upper = toupper(name),
        lower = tolower(name),
        none = name
      )
      return(nm)
    }
    nm <- switch(case,
      title = ifelse(.is_single_case(y), .title_force(name), name),
      upper = toupper(name),
      lower = tolower(name),
      none = name
    )
    fm <- switch(case, upper = toupper(form), lower = tolower(form), form)
    ifelse(is.na(form), nm, paste(nm, fm))
  })
}

#' Split a company name into name and legal form
#'
#' @inheritParams clean_company_names
#'
#' @return A data frame with columns `input`, `name` (without the legal form)
#'   and `legal_form` (canonical spelling, `NA` when none was found).
#' @export
#' @examples
#' split_legal_form(c("Apple Inc.", "Volkswagen AG", "Bakery Ltd", "Plain Name"))
split_legal_form <- function(x, country = NULL) {
  x <- .as_chr(x)
  tab <- legal_forms(country)
  y <- .clean_basic(x)
  sp <- .split_legal_vec(y, tab)
  data.frame(input = x, name = sp$name, legal_form = sp$form,
             stringsAsFactors = FALSE)
}

.generic_words <- c(
  "group", "holding", "holdings", "international", "intl", "global",
  "worldwide", "company", "corporation", "co", "corp", "inc", "ltd",
  "limited", "incorporated", "llc"
)

#' Build a matching key for company names
#'
#' Creates a normalized key that is identical for different spellings of the
#' same company: lower case, accents and punctuation removed, legal form
#' removed, the words `the` and `and` removed and (optionally) generic words
#' such as `group`, `holdings` or `international` removed.
#'
#' @inheritParams clean_company_names
#' @param drop_generic Logical; also drop generic words (default `TRUE`).
#'
#' @return A character vector of keys; `NA` for missing or empty names.
#' @seealso [group_companies()], [company_similarity()]
#' @export
#' @examples
#' company_key(c("The Coca-Cola Company, Inc.", "ACME, Incorporated", "Acme Inc"))
company_key <- function(x, country = NULL, drop_generic = TRUE) {
  tab <- legal_forms(country)
  .apply_unique(x, function(u) {
    y <- .clean_basic(u)
    sp <- .split_legal_vec(y, tab)
    k <- .plain(sp$name)
    k <- gsub("\\b(the|and)\\b", " ", k, perl = TRUE)
    if (drop_generic) {
      pat <- paste0("\\b(", paste(.generic_words, collapse = "|"), ")\\b")
      stripped <- trimws(gsub(pat, " ", k, perl = TRUE))
      stripped <- gsub("[[:space:]]+", " ", stripped)
      use <- !is.na(k) & !is.na(stripped) & nzchar(stripped)
      k[use] <- stripped[use]
    }
    k <- trimws(gsub("[[:space:]]+", " ", k))
    k[!is.na(k) & !nzchar(k)] <- NA_character_
    k
  })
}

#' Similarity between company names
#'
#' Computes a similarity score between 0 (different) and 1 (identical) for
#' pairs of company names, by default after reducing both names to their
#' [company_key()].
#'
#' @param x,y Character vectors of company names (recycled to a common
#'   length).
#' @param method `"levenshtein"` (default; normalized edit distance) or
#'   `"jaccard"` (overlap of words).
#' @param use_key Logical; compare [company_key()] values (default) or the
#'   raw strings.
#' @inheritParams clean_company_names
#'
#' @return A numeric vector of similarity scores (`NA` where either name is
#'   missing).
#' @export
#' @examples
#' company_similarity("Acme Inc", "ACME Incorporated")
#' company_similarity(c("Acme", "Globex"), c("Acne", "Initech"))
company_similarity <- function(x, y, method = c("levenshtein", "jaccard"),
                               country = NULL, use_key = TRUE) {
  method <- match.arg(method)
  x <- .as_chr(x)
  y <- .as_chr(y)
  if (length(x) == 0L || length(y) == 0L) return(numeric(0))
  n <- max(length(x), length(y))
  x <- rep_len(x, n)
  y <- rep_len(y, n)
  if (use_key) {
    kx <- company_key(x, country)
    ky <- company_key(y, country)
  } else {
    kx <- x
    ky <- y
  }
  vapply(seq_len(n), function(i) {
    a <- kx[i]
    b <- ky[i]
    if (is.na(a) || is.na(b)) return(NA_real_)
    if (method == "levenshtein") {
      m <- max(nchar(a), nchar(b))
      if (m == 0L) return(1)
      1 - as.numeric(adist(a, b)) / m
    } else {
      ta <- unique(strsplit(a, " ", fixed = TRUE)[[1]])
      tb <- unique(strsplit(b, " ", fixed = TRUE)[[1]])
      u <- length(union(ta, tb))
      if (u == 0L) return(1)
      length(intersect(ta, tb)) / u
    }
  }, numeric(1))
}

#' Group duplicate or near-duplicate company names
#'
#' Assigns a group id to company names that refer to the same company. Names
#' are compared through their [company_key()]. With `threshold = 1` only
#' identical keys are grouped; with a lower threshold similar keys (for
#' example typos) are merged using normalized edit distance. Grouping is
#' greedy: the most frequent keys become group representatives.
#'
#' @param x A character vector of company names.
#' @param threshold Similarity threshold between 0 and 1 (default `1`).
#' @inheritParams clean_company_names
#'
#' @return A data frame with columns `input`, `name_clean`, `key`,
#'   `group_id` and `group_name` (the most common cleaned name in the group).
#' @export
#' @examples
#' x <- c("Acme Inc", "ACME, Inc.", "Acme Incorporated", "Globex Corp", "Globx Corp")
#' group_companies(x)
#' group_companies(x, threshold = 0.8)
group_companies <- function(x, threshold = 1, country = NULL) {
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) ||
      threshold < 0 || threshold > 1) {
    stop("`threshold` must be a single number between 0 and 1.", call. = FALSE)
  }
  x <- .as_chr(x)
  key <- company_key(x, country)
  cleaned <- clean_company_names(x, legal_form = "standardize", country = country)
  ukeys <- unique(key[!is.na(key)])
  gid <- rep(NA_integer_, length(x))
  if (length(ukeys)) {
    cnt <- tabulate(match(key[!is.na(key)], ukeys), nbins = length(ukeys))
    ukeys <- ukeys[order(-cnt, seq_along(ukeys))]
    cl <- integer(length(ukeys))
    if (threshold >= 1) {
      cl <- seq_along(ukeys)
    } else {
      reps <- character(0)
      for (i in seq_along(ukeys)) {
        k <- ukeys[i]
        j <- NA_integer_
        if (length(reps)) {
          d <- as.numeric(adist(k, reps))
          m <- pmax(nchar(k), nchar(reps))
          sim <- ifelse(m == 0, 1, 1 - d / m)
          best <- which.max(sim)
          if (sim[best] >= threshold) j <- best
        }
        if (is.na(j)) {
          reps <- c(reps, k)
          j <- length(reps)
        }
        cl[i] <- j
      }
    }
    gid <- cl[match(key, ukeys)]
  }
  group_name <- rep(NA_character_, length(x))
  ok <- !is.na(gid)
  if (any(ok)) {
    canon <- vapply(split(cleaned[ok], gid[ok]), function(v) {
      t <- table(v)
      names(t)[which.max(t)]
    }, character(1))
    group_name[ok] <- unname(canon[as.character(gid[ok])])
  }
  data.frame(input = x, name_clean = cleaned, key = key,
             group_id = as.integer(gid), group_name = group_name,
             stringsAsFactors = FALSE)
}
