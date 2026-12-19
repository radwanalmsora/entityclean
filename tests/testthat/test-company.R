test_that("clean_company_names standardizes legal forms and case", {
  expect_equal(clean_company_names("acme, inc."), "Acme Inc")
  expect_equal(clean_company_names("Microsoft Corporation"), "Microsoft Corp")
  expect_equal(clean_company_names("siemens ag"), "Siemens AG")
  expect_equal(clean_company_names("BMW GmbH & Co. KG"), "BMW GmbH & Co KG")
})

test_that("legal forms can be removed or kept", {
  expect_equal(clean_company_names("Acme Holdings Ltd.", legal_form = "remove"),
               "Acme Holdings")
  expect_equal(clean_company_names("Acme Ltd.", legal_form = "keep", case = "none"),
               "Acme Ltd.")
})

test_that("case options work", {
  expect_equal(clean_company_names("acme inc", case = "upper"), "ACME INC")
  expect_equal(clean_company_names("ACME INC", case = "lower"), "acme inc")
})

test_that("NA and empty input are handled", {
  expect_equal(clean_company_names(c(NA, "acme")), c(NA, "Acme"))
  expect_equal(clean_company_names(character(0)), character(0))
})

test_that("country restricts legal form detection", {
  expect_true("GmbH" %in% legal_forms("DE")$canonical)
  expect_false("Inc" %in% legal_forms("DE")$canonical)
  expect_true("Inc" %in% legal_forms("United States")$canonical)
})

test_that("split_legal_form returns name and legal form", {
  r <- split_legal_form(c("Foo Ltd", "Bar"))
  expect_equal(r$name, c("Foo", "Bar"))
  expect_equal(r$legal_form, c("Ltd", NA))
})

test_that("company_key is identical for spelling variants", {
  k <- company_key(c("Acme Inc", "ACME, Incorporated", "The Acme Company"))
  expect_equal(k, rep("acme", 3))
  expect_equal(company_key("The Coca-Cola Company, Inc."), "coca cola")
})

test_that("company_similarity works", {
  expect_equal(company_similarity("Acme Inc", "ACME Incorporated"), 1)
  expect_equal(company_similarity("Acme", "Acne"), 0.75)
  expect_equal(company_similarity("Acme", "Acme Globex", method = "jaccard"), 0.5)
})

test_that("group_companies groups variants", {
  x <- c("Acme Inc", "ACME, Inc.", "Acme Incorporated", "Globex Corp")
  g <- group_companies(x)
  expect_equal(g$group_id, c(1L, 1L, 1L, 2L))
  expect_equal(g$group_name[1], "Acme Inc")
  g2 <- group_companies(c("Globex Corp", "Globx Corp"), threshold = 0.8)
  expect_equal(length(unique(g2$group_id)), 1L)
  expect_error(group_companies(x, threshold = 2))
})
