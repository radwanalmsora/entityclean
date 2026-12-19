test_that("remove_accents transliterates common Latin letters", {
  x <- paste0("Caf", intToUtf8(233), " Z", intToUtf8(252), "rich")
  expect_equal(remove_accents(x), "Cafe Zurich")
  expect_equal(remove_accents(paste0("Stra", intToUtf8(223), "e")), "Strasse")
  expect_equal(remove_accents(c("plain", NA)), c("plain", NA))
  expect_equal(remove_accents(character(0)), character(0))
})

test_that("country_code converts names, ISO3 and aliases", {
  expect_equal(country_code(c("uk", "Germany", "USA", "xx")),
               c("GB", "DE", "US", NA))
  expect_equal(country_code("Japan", to = "calling_code"), 81L)
  expect_equal(country_code("fr", to = "iso3"), "FRA")
})

test_that("country_metadata has the expected structure", {
  m <- country_metadata()
  expect_s3_class(m, "data.frame")
  expect_true(all(c("iso2", "iso3", "name", "calling_code", "nsn_min",
                    "nsn_max", "trunk_prefix", "postal_regex") %in% names(m)))
  expect_false(anyDuplicated(m$iso2) > 0)
  expect_true(all(m$nsn_min <= m$nsn_max))
})
