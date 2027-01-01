# .grouped_list -----------------------------------------------------

# Assert the structure directly: a `str()` snapshot also captured base R's
# print layout, which changes between R versions.
test_that(".grouped_list works with non-syntactic group names", {
  grp <- "my non-syntactic name"
  result <- sleep |>
    rename("my non-syntactic name" = group) |>
    .grouped_list(grouping.var = `my non-syntactic name`)

  expect_named(result, c("data", "title"))
  expect_identical(result$title, c("1", "2"))
  expect_s3_class(result$data, "vctrs_list_of")
  expect_identical(purrr::map_int(result$data, nrow), c(10L, 10L))
  expect_identical(
    purrr::map(result$data, names),
    rep(list(c("extra", grp, "ID")), 2L)
  )
  expect_true(all(purrr::map_lgl(result$data, \(d) is.factor(d[[grp]]))))
  expect_identical(
    purrr::map(result$data, \(d) unique(as.character(d[[grp]]))),
    list("1", "2")
  )
  expect_identical(result$data[[1L]]$extra, sleep$extra[sleep$group == "1"])
})

test_that(".grouped_list drops NA rows in grouping variable", {
  df <- tibble::tibble(grp = c("a", NA, "b", "a"), val = 1:4)
  result <- .grouped_list(df, grouping.var = grp)
  expect_identical(result$title, c("a", "b"))
  expect_identical(purrr::map_int(result$data, nrow), c(2L, 1L))
})

# group ordering depends on column type (issue #792)
if (requireNamespace("patrick", quietly = TRUE)) {
  patrick::with_parameters_test_that(
    ".grouped_list group order: {type}",
    {
      df <- tibble::tibble(grp = grp_vals, val = 1:9)
      expect_identical(.grouped_list(df, grouping.var = grp)$title, expected)
    },
    .cases = tibble::tibble(
      type = c(
        "character (appearance order)",
        "integer (sorted)",
        "factor (level order)"
      ),
      grp_vals = list(
        c(rep("3", 3L), rep("1", 3L), rep("2", 3L)),
        c(rep(3L, 3L), rep(1L, 3L), rep(2L, 3L)),
        factor(
          c(rep("3", 3L), rep("1", 3L), rep("2", 3L)),
          levels = c("3", "1", "2")
        )
      ),
      expected = list(
        c("3", "1", "2"),
        c("1", "2", "3"),
        c("3", "1", "2")
      )
    )
  )
}

# .cat_counter -----------------------------------------------------

test_that(".cat_counter preserves factor order and returns no empty groups", {
  df <- tibble::tibble(
    y = factor(
      c("g1", "g1", "g1", "g2", "g2"),
      levels = c("g2", "g1", "unused")
    ),
    x = factor(c("a", "a", "b", "a", "b"), levels = c("a", "b", "unused"))
  )

  result <- .cat_counter(df, x, y)
  grouped_result <- .cat_counter(dplyr::group_by(df, x), x, y)

  expect_false(dplyr::is_grouped_df(result))
  expect_identical(grouped_result, result)
  expect_identical(as.character(result$y), c("g2", "g2", "g1", "g1"))
  expect_identical(as.character(result$x), c("a", "b", "a", "b"))
  expect_identical(result$counts, c(1L, 1L, 2L, 1L))
  expect_identical(
    result$perc,
    c(1 / 2 * 100, 1 / 2 * 100, 2 / 3 * 100, 1 / 3 * 100)
  )
  expect_identical(levels(result$y), c("g2", "g1", "unused"))
  expect_identical(levels(result$x), c("a", "b", "unused"))
})

# descriptive_data -----------------------------------------------------

test_that("descriptive_data keeps empty `x` levels but not empty `y` levels", {
  df <- tibble::tibble(
    y = factor(c("g1", "g1", "g2"), levels = c("g2", "g1", "unused")),
    x = factor(c("a", "b", "a"), levels = c("b", "a", "unused"), ordered = TRUE)
  )

  result <- descriptive_data(df, x, y)

  expect_identical(
    result$y,
    factor(rep(c("g2", "g1"), each = 3L), levels = c("g2", "g1"))
  )
  expect_identical(
    result$x,
    factor(rep(levels(df$x), 2L), levels = levels(df$x))
  )
  expect_identical(result$counts, c(0L, 1L, 0L, 1L, 1L, 0L))
  expect_identical(result$perc, c(0, 100, 0, 50, 50, 0))
  expect_identical(result$.label, c(NA, "100%", NA, "50%", "50%", NA))
})

# .validate_palette ------------------------------------

test_that(".validate_palette warns and returns default for old-style palette", {
  expect_warning(
    expect_identical(.validate_palette("Dark2"), "ggthemes::gdoc"),
    regexp = "not in the required"
  )
  expect_identical(.validate_palette("ggthemes::gdoc"), "ggthemes::gdoc")
})

# .eval_f ------------------------------------

test_that(".eval_f surfaces errors as warnings", {
  f <- function() stop("Not working", call. = FALSE)
  expect_warning(
    expect_null(.eval_f(f)),
    regexp = "results are omitted from the plot",
    class = "ggstatsplot_computation_failed"
  )
  expect_no_warning(expect_null(.eval_f(f, .quiet = TRUE)))
})
