test_that("pipeline_dir_slug produces clean, bounded, deterministic paths", {
  iter_simple <- data.frame(
    var_exp = "Progressor",
    var_dep = "risk6",
    stringsAsFactors = FALSE
  )
  slug1 <- pipeline_dir_slug(iter_simple)
  expect_equal(slug1, file.path("var_exp-Progressor", "var_dep-risk6"))

  # Complex/long values are truncated and deterministically hashed
  iter_complex <- list(
    var_exp = "Progressor",
    var_int = c("Progressor", "C9", "IL17", "IFNg", "TNFa", "extra_long_term_name")
  )
  slug_a <- pipeline_dir_slug(iter_complex, max_segment = 36L)
  slug_b <- pipeline_dir_slug(iter_complex, max_segment = 36L)
  expect_identical(slug_a, slug_b)
  parts <- strsplit(slug_a, "/", fixed = TRUE)[[1L]]
  expect_true(all(nchar(parts) <= 36L))
  expect_match(parts[[2L]], "_[0-9a-f]{8}$")
})

test_that("pipeline_index_register and pipeline_index_find work cleanly", {
  tmp_dir <- tempfile("pl-idx-test-")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  it1 <- list(var_exp = "Progressor", var_dep = "risk6")
  it2 <- list(var_exp = "Control", var_dep = "risk6")
  d1 <- pipeline_dir_slug(it1)
  d2 <- pipeline_dir_slug(it2)

  pipeline_index_register(tmp_dir, file.path(tmp_dir, d1), it1)
  pipeline_index_register(tmp_dir, file.path(tmp_dir, d2), it2)

  expect_true(file.exists(file.path(tmp_dir, "RUN_INDEX.csv")))
  expect_true(file.exists(file.path(tmp_dir, "RUN_INDEX.md")))

  found <- pipeline_index_find(tmp_dir, var_exp = "Progressor", var_dep = "risk6")
  expect_equal(found, file.path(tmp_dir, d1))
  expect_equal(length(pipeline_index_find(tmp_dir, var_dep = "risk6")), 2L)
  expect_equal(length(pipeline_index_find(tmp_dir, var_exp = "Missing")), 0L)
})
