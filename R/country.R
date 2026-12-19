# Country metadata ------------------------------------------------------------
# Fields: ISO2 ~ ISO3 ~ name ~ calling code ~ min NSN length ~ max NSN length
#         ~ trunk prefix ~ postal code regex (empty = no postal system / unknown)
# NSN = national significant number (the number without trunk prefix and
# country code). Lengths are structural checks, not full numbering plans.

.country_lines <- c(
  "US~USA~United States~1~10~10~1~^\\d{5}(-\\d{4})?$",
  "CA~CAN~Canada~1~10~10~1~^[ABCEGHJ-NPRSTVXY]\\d[ABCEGHJ-NPRSTV-Z] ?\\d[ABCEGHJ-NPRSTV-Z]\\d$",
  "GB~GBR~United Kingdom~44~9~10~0~^(GIR ?0AA|[A-Z]{1,2}\\d[A-Z\\d]? ?\\d[A-Z]{2})$",
  "IE~IRL~Ireland~353~7~10~0~^([AC-FHKNPRTV-Y]\\d{2}|D6W) ?[0-9AC-FHKNPRTV-Y]{4}$",
  "DE~DEU~Germany~49~6~13~0~^\\d{5}$",
  "FR~FRA~France~33~9~9~0~^\\d{5}$",
  "ES~ESP~Spain~34~9~9~~^\\d{5}$",
  "IT~ITA~Italy~39~6~12~~^\\d{5}$",
  "NL~NLD~Netherlands~31~9~9~0~^\\d{4} ?[A-Z]{2}$",
  "BE~BEL~Belgium~32~8~9~0~^\\d{4}$",
  "CH~CHE~Switzerland~41~9~9~0~^\\d{4}$",
  "AT~AUT~Austria~43~4~13~0~^\\d{4}$",
  "LU~LUX~Luxembourg~352~4~11~~^\\d{4}$",
  "SE~SWE~Sweden~46~7~13~0~^\\d{3} ?\\d{2}$",
  "NO~NOR~Norway~47~8~8~~^\\d{4}$",
  "DK~DNK~Denmark~45~8~8~~^\\d{4}$",
  "FI~FIN~Finland~358~5~12~0~^\\d{5}$",
  "IS~ISL~Iceland~354~7~9~~^\\d{3}$",
  "PL~POL~Poland~48~9~9~~^\\d{2}-?\\d{3}$",
  "PT~PRT~Portugal~351~9~9~~^\\d{4}(-\\d{3})?$",
  "GR~GRC~Greece~30~10~10~~^\\d{3} ?\\d{2}$",
  "CZ~CZE~Czechia~420~9~9~~^\\d{3} ?\\d{2}$",
  "SK~SVK~Slovakia~421~9~9~0~^\\d{3} ?\\d{2}$",
  "HU~HUN~Hungary~36~8~9~06~^\\d{4}$",
  "RO~ROU~Romania~40~9~9~0~^\\d{6}$",
  "BG~BGR~Bulgaria~359~7~9~0~^\\d{4}$",
  "HR~HRV~Croatia~385~8~9~0~^\\d{5}$",
  "SI~SVN~Slovenia~386~8~8~0~^\\d{4}$",
  "RS~SRB~Serbia~381~8~9~0~^\\d{5,6}$",
  "RU~RUS~Russia~7~10~10~8~^\\d{6}$",
  "UA~UKR~Ukraine~380~9~9~0~^\\d{5}$",
  "TR~TUR~Turkey~90~10~10~0~^\\d{5}$",
  "IL~ISR~Israel~972~8~9~0~^\\d{5}(\\d{2})?$",
  "SA~SAU~Saudi Arabia~966~8~9~0~^\\d{5}(-\\d{4})?$",
  "AE~ARE~United Arab Emirates~971~8~9~0~",
  "QA~QAT~Qatar~974~8~8~~",
  "KW~KWT~Kuwait~965~8~8~~^\\d{5}$",
  "BH~BHR~Bahrain~973~8~8~~^\\d{3,4}$",
  "OM~OMN~Oman~968~8~8~~^\\d{3}$",
  "JO~JOR~Jordan~962~8~9~0~^\\d{5}$",
  "LB~LBN~Lebanon~961~7~8~0~^\\d{4}( ?\\d{4})?$",
  "EG~EGY~Egypt~20~8~10~0~^\\d{5}$",
  "MA~MAR~Morocco~212~9~9~0~^\\d{5}$",
  "DZ~DZA~Algeria~213~8~9~0~^\\d{5}$",
  "TN~TUN~Tunisia~216~8~8~~^\\d{4}$",
  "IQ~IRQ~Iraq~964~8~10~0~^\\d{5}$",
  "YE~YEM~Yemen~967~6~9~0~",
  "ZA~ZAF~South Africa~27~9~9~0~^\\d{4}$",
  "NG~NGA~Nigeria~234~7~10~0~^\\d{6}$",
  "KE~KEN~Kenya~254~9~9~0~^\\d{5}$",
  "GH~GHA~Ghana~233~9~9~0~",
  "ET~ETH~Ethiopia~251~9~9~0~^\\d{4}$",
  "TZ~TZA~Tanzania~255~9~9~0~^\\d{5}$",
  "UG~UGA~Uganda~256~9~9~0~",
  "IN~IND~India~91~10~10~0~^[1-9]\\d{2} ?\\d{3}$",
  "PK~PAK~Pakistan~92~9~10~0~^\\d{5}$",
  "BD~BGD~Bangladesh~880~8~10~0~^\\d{4}$",
  "LK~LKA~Sri Lanka~94~9~9~0~^\\d{5}$",
  "NP~NPL~Nepal~977~8~10~0~^\\d{5}$",
  "CN~CHN~China~86~9~12~0~^\\d{6}$",
  "HK~HKG~Hong Kong~852~8~8~~",
  "TW~TWN~Taiwan~886~8~9~0~^\\d{3}(\\d{2,3})?$",
  "JP~JPN~Japan~81~9~10~0~^\\d{3}-?\\d{4}$",
  "KR~KOR~South Korea~82~8~10~0~^\\d{5}$",
  "SG~SGP~Singapore~65~8~8~~^\\d{6}$",
  "MY~MYS~Malaysia~60~7~10~0~^\\d{5}$",
  "TH~THA~Thailand~66~8~9~0~^\\d{5}$",
  "VN~VNM~Vietnam~84~9~10~0~^\\d{5,6}$",
  "ID~IDN~Indonesia~62~8~12~0~^\\d{5}$",
  "PH~PHL~Philippines~63~8~10~0~^\\d{4}$",
  "AU~AUS~Australia~61~9~9~0~^\\d{4}$",
  "NZ~NZL~New Zealand~64~8~10~0~^\\d{4}$",
  "BR~BRA~Brazil~55~10~11~0~^\\d{5}-?\\d{3}$",
  "AR~ARG~Argentina~54~10~11~0~^([A-Z]\\d{4}[A-Z]{3}|\\d{4})$",
  "MX~MEX~Mexico~52~10~10~~^\\d{5}$",
  "CL~CHL~Chile~56~9~9~~^\\d{7}$",
  "CO~COL~Colombia~57~8~10~~^\\d{6}$",
  "PE~PER~Peru~51~8~9~0~^\\d{5}$",
  "VE~VEN~Venezuela~58~10~10~0~^\\d{4}$"
)

.country_alias <- c(
  "uk" = "GB", "great britain" = "GB", "britain" = "GB", "england" = "GB",
  "scotland" = "GB", "wales" = "GB", "northern ireland" = "GB",
  "usa" = "US", "u s a" = "US", "u s" = "US", "america" = "US",
  "united states of america" = "US", "uae" = "AE", "emirates" = "AE",
  "russian federation" = "RU", "czech republic" = "CZ", "turkiye" = "TR",
  "korea" = "KR", "republic of korea" = "KR", "viet nam" = "VN",
  "holland" = "NL", "the netherlands" = "NL", "ksa" = "SA"
)

.country_table <- function() {
  parts <- strsplit(.country_lines, "~", fixed = TRUE)
  m <- do.call(rbind, lapply(parts, function(p) {
    length(p) <- 8L
    p[is.na(p)] <- ""
    p
  }))
  data.frame(
    iso2 = m[, 1], iso3 = m[, 2], name = m[, 3],
    calling_code = as.integer(m[, 4]),
    nsn_min = as.integer(m[, 5]), nsn_max = as.integer(m[, 6]),
    trunk_prefix = m[, 7], postal_regex = m[, 8],
    stringsAsFactors = FALSE
  )
}

# Convert country names / ISO2 / ISO3 / common aliases to ISO2 (NA if unknown)
.iso2 <- function(x) {
  x <- .as_chr(x)
  tab <- .country_table()
  out <- rep(NA_character_, length(x))
  u <- toupper(trimws(x))
  key <- tolower(trimws(gsub("[.]", "", x)))

  i <- !is.na(u) & u %in% tab$iso2
  out[i] <- u[i]
  i <- is.na(out) & !is.na(u) & u %in% tab$iso3
  out[i] <- tab$iso2[match(u[i], tab$iso3)]
  nm <- tolower(tab$name)
  i <- is.na(out) & !is.na(key) & key %in% nm
  out[i] <- tab$iso2[match(key[i], nm)]
  i <- is.na(out) & !is.na(key) & key %in% names(.country_alias)
  out[i] <- unname(.country_alias[key[i]])
  out
}

# Recycle/validate a `country` argument to length n (ISO2, NA when unknown)
.resolve_country <- function(country, n, arg = "country") {
  if (is.null(country)) return(rep(NA_character_, n))
  country <- .as_chr(country)
  if (!length(country)) return(rep(NA_character_, n))
  if (!(length(country) == 1L || length(country) == n)) {
    stop("`", arg, "` must have length 1 or the same length as `x`.", call. = FALSE)
  }
  iso <- .iso2(country)
  bad <- is.na(iso) & !is.na(country) & nzchar(trimws(country))
  if (any(bad)) {
    warning("Unrecognised country value(s): ",
            paste(unique(country[bad]), collapse = ", "), call. = FALSE)
  }
  rep_len(iso, n)
}

#' Country metadata used by entityclean
#'
#' Returns the built-in table of country metadata that powers phone and postal
#' code handling: ISO codes, English name, international calling code, minimum
#' and maximum length of the national significant number (the number without
#' country code and trunk prefix), the national trunk prefix and a regular
#' expression describing valid postal codes.
#'
#' The lengths are structural plausibility checks and not a full numbering
#' plan. Where several countries share a calling code (for example `+1`),
#' the first country in the table is used when a number is parsed without a
#' `country` hint (`US` for `+1`, `RU` for `+7`).
#'
#' @return A data frame with columns `iso2`, `iso3`, `name`, `calling_code`,
#'   `nsn_min`, `nsn_max`, `trunk_prefix` and `postal_regex`.
#' @export
#' @examples
#' head(country_metadata())
#' subset(country_metadata(), iso2 == "DE")
country_metadata <- function() {
  .country_table()
}

#' Convert country names and codes
#'
#' Recognises ISO 3166-1 alpha-2 codes, alpha-3 codes, English country names
#' and a few common aliases (for example `"UK"`, `"USA"`, `"UAE"`), and
#' converts them to the requested representation.
#'
#' @param x A character vector of country names or codes.
#' @param to Output type: `"iso2"` (default), `"iso3"`, `"name"` or
#'   `"calling_code"`.
#'
#' @return A vector the same length as `x`; `NA` for unrecognised input.
#'   `calling_code` is returned as an integer vector.
#' @export
#' @examples
#' country_code(c("uk", "Germany", "USA", "xx"))
#' country_code("Japan", to = "calling_code")
country_code <- function(x, to = c("iso2", "iso3", "name", "calling_code")) {
  to <- match.arg(to)
  iso <- .iso2(x)
  tab <- .country_table()
  idx <- match(iso, tab$iso2)
  switch(to,
    iso2 = iso,
    iso3 = tab$iso3[idx],
    name = tab$name[idx],
    calling_code = tab$calling_code[idx]
  )
}
