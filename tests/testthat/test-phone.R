test_that("clean_phone formats US numbers", {
  expect_equal(clean_phone("(415) 555-2671", "US"), "+14155552671")
  expect_equal(clean_phone("1-415-555-2671", "US"), "+14155552671")
  expect_equal(clean_phone("+14155552671", format = "national"), "(415) 555-2671")
  expect_equal(clean_phone("415.555.2671", "US", format = "international"),
               "+1 415-555-2671")
})

test_that("international numbers need no country", {
  p <- phone_parse("+44 20 7946 0958")
  expect_equal(p$country, "GB")
  expect_equal(p$calling_code, 44L)
  expect_equal(p$national_number, "2079460958")
  expect_true(p$valid)
  expect_equal(p$international, "+44 20 7946 0958")
  expect_equal(p$national, "020 7946 0958")
  expect_equal(p$e164, "+442079460958")
})

test_that("international call prefix and (0) are handled", {
  expect_equal(clean_phone("0049 30 123456"), "+4930123456")
  expect_equal(clean_phone("+44 (0)20 7946 0958"), "+442079460958")
})

test_that("trunk prefixes are removed", {
  expect_equal(clean_phone("01 23 45 67 89", "FR"), "+33123456789")
  expect_equal(clean_phone("01 23 45 67 89", "FR", format = "national"),
               "01 23 45 67 89")
})

test_that("per-row countries are supported", {
  expect_equal(clean_phone(c("0123456789", "415-555-2671"), country = c("FR", "US")),
               c("+33123456789", "+14155552671"))
})

test_that("extensions are parsed", {
  p <- phone_parse("+1 415 555 2671 ext. 123")
  expect_equal(p$extension, "123")
  expect_equal(p$rfc3966, "tel:+14155552671;ext=123")
  expect_equal(p$national, "(415) 555-2671 ext. 123")
})

test_that("non-ASCII digits are accepted", {
  x <- "+\u0669\u0666\u0666 \u0665\u0660 \u0661\u0662\u0663 \u0664\u0665\u0666\u0667"
  expect_equal(clean_phone(x), "+966501234567")
  expect_equal(phone_country(x), "SA")
})

test_that("invalid numbers are flagged", {
  expect_equal(validate_phone(c("+14155552671", "12345", NA), "US"),
               c(TRUE, FALSE, NA))
  expect_true(is.na(clean_phone("123", "US")))
  expect_equal(clean_phone("123", "US", invalid = "keep"), "123")
  expect_false(validate_phone("+999 123456"))
  expect_false(validate_phone("4155552671"))
  expect_false(validate_phone("abc 123", "US"))
})

test_that("extract_phones finds numbers in text", {
  r <- extract_phones("Call +1 415 555 2671 or 020 7946 0958 today", country = "GB")
  expect_equal(r[[1]], c("+14155552671", "+442079460958"))
  expect_equal(extract_phones(NA)[[1]], character(0))
})

test_that("bad country values warn", {
  expect_warning(phone_parse("123", country = "Atlantis"))
  expect_error(phone_parse(c("1", "2", "3"), country = c("US", "FR")))
})
