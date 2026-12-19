# Internal helpers shared by all modules ---------------------------------

.as_chr <- function(x) {
  if (is.null(x)) return(character(0))
  if (is.factor(x)) x <- as.character(x)
  if (!is.character(x)) x <- as.character(x)
  enc2utf8(x)
}

.strip_invisible <- function(x) {
  gsub("[\u200b\u200c\u200d\u200e\u200f\ufeff\u00ad]", "", x)
}

.squish <- function(x) {
  x <- gsub("\u00a0", " ", x, fixed = TRUE)
  x <- gsub("[[:space:][:cntrl:]]+", " ", x)
  trimws(x)
}

# Apply `f` to the unique values of `x` only, then map back.
.apply_unique <- function(x, f, ...) {
  x <- .as_chr(x)
  if (length(x) == 0L) return(x)
  u <- unique(x)
  res <- f(u, ...)
  res[match(x, u)]
}

# Case handling -------------------------------------------------------------

.is_single_case <- function(x) {
  !is.na(x) & (x == tolower(x) | x == toupper(x))
}

.title_force <- function(x) {
  y <- tolower(x)
  y <- gsub("(^|[[:space:]\\-/(])(\\p{L})", "\\1\\U\\2", y, perl = TRUE)
  gsub(
    "(?<=[[:space:]])(And|Of|The|De|Del|Der|Den|Di|Da|Du|Des|La|Le|Les|Von|Van|Et|Und|For)(?=[[:space:]])",
    "\\L\\1", y, perl = TRUE
  )
}

# Title-case only strings that are entirely upper or lower case. Mixed-case
# strings (e.g. "iPhone Store", "McDonald's") are assumed to be intentional.
.title_case <- function(x) {
  out <- x
  single <- .is_single_case(x)
  if (any(single)) out[single] <- .title_force(x[single])
  out
}

.apply_case <- function(x, case) {
  switch(case,
    title = .title_case(x),
    upper = toupper(x),
    lower = tolower(x),
    none = x
  )
}

# Accent removal ------------------------------------------------------------

.accent_groups <- list(
  a = "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u0101\u0103\u0105",
  A = "\u00c0\u00c1\u00c2\u00c3\u00c4\u00c5\u0100\u0102\u0104",
  c = "\u00e7\u0107\u010d", C = "\u00c7\u0106\u010c",
  d = "\u010f\u0111\u00f0", D = "\u010e\u0110\u00d0",
  e = "\u00e8\u00e9\u00ea\u00eb\u0113\u0117\u0119\u011b",
  E = "\u00c8\u00c9\u00ca\u00cb\u0112\u0116\u0118\u011a",
  g = "\u011f", G = "\u011e",
  i = "\u00ec\u00ed\u00ee\u00ef\u012b\u012f\u0131",
  I = "\u00cc\u00cd\u00ce\u00cf\u012a\u012e\u0130",
  l = "\u0142\u013e", L = "\u0141\u013d",
  n = "\u00f1\u0144\u0148", N = "\u00d1\u0143\u0147",
  o = "\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u014d\u0151",
  O = "\u00d2\u00d3\u00d4\u00d5\u00d6\u00d8\u014c\u0150",
  r = "\u0159", R = "\u0158",
  s = "\u015b\u0161\u015f\u0219", S = "\u015a\u0160\u015e\u0218",
  t = "\u0163\u021b\u0165", T = "\u0162\u021a\u0164",
  u = "\u00f9\u00fa\u00fb\u00fc\u016b\u016f\u0171",
  U = "\u00d9\u00da\u00db\u00dc\u016a\u016e\u0170",
  y = "\u00fd\u00ff", Y = "\u00dd\u0178",
  z = "\u017a\u017c\u017e", Z = "\u0179\u017b\u017d"
)

.accent_multi <- c(
  "\u00df" = "ss", "\u00e6" = "ae", "\u00c6" = "AE", "\u0153" = "oe",
  "\u0152" = "OE", "\u00fe" = "th", "\u00de" = "Th"
)

#' Remove accents and diacritics
#'
#' Replaces accented Latin letters with their plain ASCII equivalents
#' (for example `e` with acute becomes `e`, the German sharp s becomes `ss`).
#' The transliteration is implemented in pure R, so it gives identical results
#' on every platform. Characters outside the supported Latin range (for
#' example Cyrillic, Arabic or CJK text) are left untouched.
#'
#' @param x A character vector (factors and other vectors are coerced).
#'
#' @return A character vector of the same length as `x`.
#' @export
#' @examples
#' x <- paste0("Caf", intToUtf8(233), " Z", intToUtf8(252), "rich")
#' remove_accents(x)
remove_accents <- function(x) {
  x <- .as_chr(x)
  idx <- which(!is.na(x) & grepl("[^[:ascii:]]", x, perl = TRUE))
  if (length(idx)) {
    y <- x[idx]
    for (nm in names(.accent_groups)) {
      y <- gsub(paste0("[", .accent_groups[[nm]], "]"), nm, y)
    }
    for (i in seq_along(.accent_multi)) {
      y <- gsub(names(.accent_multi)[i], .accent_multi[[i]], y, fixed = TRUE)
    }
    x[idx] <- y
  }
  x
}

# Lower-case, accent-free, punctuation-free form used for matching.
.plain <- function(x) {
  x <- tolower(remove_accents(x))
  x <- gsub("[.'`\u2019/]", "", x)
  x <- gsub("[^\\p{L}\\p{N}]+", " ", x, perl = TRUE)
  trimws(x)
}
