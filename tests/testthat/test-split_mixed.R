
skip_on_cran()
edc_options(edc_lookup_overwrite_warn=FALSE)


test_that("Split mixed", {
  db = edc_example(N=100) 
  
  #all datasets
  mixed_data_all = edc_split_mixed(db, verbose=FALSE, ignore_cols="crfstat")
  expect_equal(edc_lookup(dataset)$dataset,
               c("ae", "ae_long", "ae_short", "data1", "data2", "data3", "enrol", "long_mixed",
                 "long_mixed_long", "long_mixed_short", "long_pure", "short"))
  
  #tidyselection
  mixed_data = edc_split_mixed(db, datasets=c(short, "enrol", starts_with("long")), 
                               ignore_cols="crfstat", verbose=FALSE)
  
  expect_equal(edc_lookup(dataset)$dataset,
               c("ae", "data1", "data2", "data3", "enrol", "long_mixed", "long_mixed_long", 
                 "long_mixed_short", "long_pure", "short"))
  expect_equal(nrow(mixed_data$long_mixed_short), 100)
  expect_equal(nrow(mixed_data$long_mixed_long), 200)
  expect_equal(ncol(mixed_data$long_mixed_short), 3)
  expect_equal(ncol(mixed_data$long_mixed_long), 4)
  
  #content
  expect_true(all(c("long_mixed_short", "long_mixed_long") %in% names(mixed_data)))
  expect_true(!any(c("ae_short", "long_pure_short", "short_short") %in% names(mixed_data)))
  
  expect_equal(nrow(mixed_data$long_mixed_short), 100)
  expect_equal(nrow(mixed_data$long_mixed_long), 200)
  expect_equal(ncol(mixed_data$long_mixed_short), 3)
  expect_equal(ncol(mixed_data$long_mixed_long), 4)
  
})

test_that("unify() handles leading and all-NA values", {
  expect_equal(unify(c(NA, 1, 1, 1, 1)), 1)
  expect_equal(unify(c(1, 1, 1, NA, 1)), 1)
  expect_equal(unify(c(NA, "a", "a")), "a")
  expect_equal(unify(c(NA, NA, NA)), NA)
  expect_equal(unify(c(NA_real_, NA_real_)), NA_real_)
  expect_equal(unify(factor(c(NA, "a", "a"))), factor("a"))

  expect_warning(
    res <- unify(c(NA, 1, 2, 1)),
    "returning the first one \\([^)]*1[^)]*\\)"
  )
  expect_equal(res, 1)

  x = structure(c(NA, 1, 1), label = "My label")
  expect_equal(unify(x), structure(1, label = "My label"))
  expect_equal(unify(haven::labelled(c(NA, 1, 1), c(yes = 1))), haven::labelled(1, c(yes = 1)))
  expect_equal(unify(haven::labelled(c(NA_real_, NA_real_), c(yes = 1))), haven::labelled(NA_real_, c(yes = 1)))
})
