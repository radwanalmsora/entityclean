test_that("clean_address abbreviates street types", {
  expect_equal(clean_address("123 main street, springfield, il 62701", country = "US"),
               "123 Main St, Springfield, IL 62701")
  expect_equal(clean_address("123 MAIN STREET"), "123 Main St")
  expect_equal(clean_address("123 main street apartment 4b"), "123 Main St Apt 4b")
})

test_that("clean_address can expand abbreviations", {
  expect_equal(clean_address("123 Main St", abbreviations = "expand"),
               "123 Main Street")
})

test_that("clean_address handles PO boxes and blanks", {
  expect_equal(clean_address("p.o. box 77, austin, tx 78701", country = "US"),
               "PO Box 77, Austin, TX 78701")
  expect_true(is.na(clean_address(NA)))
  expect_true(is.na(clean_address("  ")))
})

test_that("german street names are handled", {
  expect_equal(clean_address("Hauptstrasse 5, Berlin", country = "DE"),
               "Hauptstr. 5, Berlin")
})

test_that("parse_address splits US addresses", {
  p <- parse_address("123 Main St, Springfield, IL 62701, USA")
  expect_equal(p$house_number, "123")
  expect_equal(p$street_name, "Main St")
  expect_equal(p$city, "Springfield")
  expect_equal(p$region, "IL")
  expect_equal(p$postal_code, "62701")
  expect_equal(p$country, "US")
})

test_that("parse_address detects units and European layouts", {
  p <- parse_address("500 Oak Ave Apt 4B, Austin, TX 78701", country = "US")
  expect_equal(p$unit, "Apt 4B")
  expect_equal(p$street, "500 Oak Ave")
  expect_equal(p$city, "Austin")
  d <- parse_address("Hauptstrasse 5, 10115 Berlin, Germany")
  expect_equal(d$street_name, "Hauptstrasse")
  expect_equal(d$house_number, "5")
  expect_equal(d$postal_code, "10115")
  expect_equal(d$city, "Berlin")
  expect_equal(d$country, "DE")
})
