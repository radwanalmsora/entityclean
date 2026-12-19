test_that("validate_postal_code checks national formats", {
  expect_equal(
    validate_postal_code(c("SW1A 1AA", "12345", "K1A 0B1", "1234"),
                         c("GB", "US", "CA", "DE")),
    c(TRUE, TRUE, TRUE, FALSE)
  )
  expect_true(is.na(validate_postal_code("00000", "AE")))
  expect_error(validate_postal_code("12345"))
})

test_that("format_postal_code applies national layouts", {
  expect_equal(format_postal_code(c("sw1a1aa", "k1a0b1", "1234ab", "123456789"),
                                  c("GB", "CA", "NL", "US")),
               c("SW1A 1AA", "K1A 0B1", "1234 AB", "12345-6789"))
  expect_equal(format_postal_code("12345", "PL"), "12-345")
  expect_true(is.na(format_postal_code("1234", "DE", invalid = "na")))
})

test_that("clean_email and validate_email work", {
  expect_equal(clean_email(c("  John.Doe@Example.COM ", "Name <Foo@Bar.com>", "bad@")),
               c("john.doe@example.com", "foo@bar.com", NA))
  expect_equal(validate_email(c("a@b.co", "bad@", "x@y", NA)),
               c(TRUE, FALSE, FALSE, NA))
  expect_equal(clean_email("mailto:Info@Site.org"), "info@site.org")
})

test_that("clean_columns cleans several columns", {
  df <- data.frame(
    name = c("acme, inc.", "SIEMENS AG"),
    tel = c("(415) 555-2671", "+49 30 123456"),
    zip = c("12345", "10115"),
    mail = c(" A@B.COM", "x"),
    cc = c("US", "DE"),
    stringsAsFactors = FALSE
  )
  out <- clean_columns(df, company = "name", phone = "tel", postal_code = "zip",
                       email = "mail", country = "cc")
  expect_equal(out$name_clean, c("Acme Inc", "Siemens AG"))
  expect_equal(out$tel_clean, c("+14155552671", "+4930123456"))
  expect_equal(out$zip_clean, c("12345", "10115"))
  expect_equal(out$mail_clean, c("a@b.com", NA))
  expect_error(clean_columns(df, company = "nope"))
  over <- clean_columns(df, company = "name", overwrite = TRUE)
  expect_equal(over$name, c("Acme Inc", "Siemens AG"))
})
