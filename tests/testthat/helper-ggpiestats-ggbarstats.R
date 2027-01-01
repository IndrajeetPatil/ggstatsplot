# shared fixtures and checks for test-ggpiestats.R and test-ggbarstats.R

# small two-way table for grouped plots
mpg_short <- dplyr::filter(
  ggplot2::mpg,
  drv %in% c("4", "f"),
  class %in% c("suv", "midsize"),
  trans %in% c("auto(l4)", "auto(l5)")
)

# automatic-transmission cars only, so `am` has a single (dropped) level
mtcars_automatic <- dplyr::filter(datasets::mtcars, am == "0")

# pre-aggregated counts where some `dataset` groups lack `measurement` levels
dropped_levels_counts <- data.frame(
  dataset = c("a", "b", "c", "c", "c", "c"),
  measurement = c("old", "old", "old", "old", "new", "new"),
  flag = c("no", "no", "yes", "no", "yes", "no"),
  count = c(6, 8, 8, 62, 6, 33)
)

# one plot per `label` value; `...` is passed on to `plot_fn`
expect_label_plots <- function(plot_fn, ...) {
  label_titles <- c(
    percentage = "checking percentage labels",
    counts = "checking count labels",
    both = "checking percentage and count labels"
  )

  for (label in names(label_titles)) {
    set.seed(123)
    vdiffr::expect_doppelganger(
      title = label_titles[[label]],
      fig = plot_fn(..., label = label, results.subtitle = FALSE)
    )
  }
}

# custom digits, title, palette, theme, and legend title
expect_custom_aesthetics_plot <- function(plot_fn) {
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "changing aesthetics works",
    fig = suppressWarnings(plot_fn(
      data = mtcars,
      x = am,
      y = cyl,
      digits.perc = 2L,
      title = "mtcars dataset",
      palette = "wesanderson::Royal2",
      ggtheme = ggplot2::theme_bw(),
      label = "counts",
      legend.title = "transmission",
      results.subtitle = FALSE
    ))
  )
}

# `legend.title` sets the legend title, and `ggplot.component` can override it
expect_legend_title <- function(plot_fn) {
  legend_title <- function(...) {
    p <- plot_fn(mtcars, cyl, results.subtitle = FALSE, ...)
    ggplot2::get_labs(p)$fill
  }

  expect_identical(legend_title(), "cyl")
  expect_identical(legend_title(legend.title = "Cylinders"), "Cylinders")
  expect_identical(
    legend_title(
      legend.title = "Cylinders",
      ggplot.component = ggplot2::guides(
        fill = ggplot2::guide_legend(nrow = 1L)
      )
    ),
    "Cylinders"
  )
  expect_identical(
    legend_title(ggplot.component = ggplot2::labs(fill = "custom")),
    "custom"
  )
}

# muffle only the expected warnings about statistics that could not be computed
# for degenerate tables, so that any other warning still fails the test
suppress_failed_stats <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (
        grepl(
          "results are omitted from the plot",
          conditionMessage(w),
          fixed = TRUE
        )
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# plots where `y` or `x` has a single level
expect_dropped_levels_plots <- function(plot_fn) {
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "works with dropped levels",
    fig = suppress_failed_stats(plot_fn(mtcars_automatic, cyl, am))
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "prop test fails with dropped levels",
    fig = suppress_failed_stats(plot_fn(mtcars_automatic, am, cyl))
  )
}

# grouped plots share one legend even when some groups lack `x` levels
expect_grouped_common_legend_plot <- function(grouped_plot_fn) {
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "common legend when levels are dropped",
    fig = grouped_plot_fn(
      data = dropped_levels_counts,
      x = measurement,
      y = flag,
      grouping.var = dataset,
      counts = count,
      results.subtitle = FALSE,
      proportion.test = FALSE
    )
  )
}

# every panel uses all levels of `x`, whether `x` is a symbol or a string
expect_grouped_x_levels_kept <- function(grouped_plot_fn) {
  levels_data <- data.frame(
    g = rep(c("a", "b"), each = 6L),
    x = c("p", "p", "q", "q", "r", "r", "q", "q", "r", "r", "r", "q"),
    y = rep(c("u", "v"), 6L)
  )
  fill_levels <- function(p) {
    lapply(1:2, function(i) {
      ggplot2::ggplot_build(p[[i]])$plot$scales$get_scales("fill")$get_limits()
    })
  }
  expected <- list(c("p", "q", "r"), c("p", "q", "r"))

  for (x_arg in list(quote(x), "x")) {
    p <- rlang::inject(grouped_plot_fn(
      levels_data,
      x = !!x_arg,
      y = y,
      grouping.var = g,
      results.subtitle = FALSE,
      proportion.test = FALSE
    ))
    expect_identical(fill_levels(p), expected)
  }
}

# default plots for one-way, unpaired two-way, and paired two-way tables, with
# and without `NA`s
expect_default_contingency_plots <- function(plot_fn) {
  cases <- rlang::quos(
    "checking one-way table - without NA" = plot_fn(
      mtcars,
      cyl,
      ratio = c(0.2, 0.2, 0.6)
    ),
    "checking one-way table - with NA" = plot_fn(ggplot2::msleep, vore),
    "checking unpaired two-way table - without NA" = plot_fn(
      mtcars,
      am,
      vs,
      ratio = c(0.4, 0.6)
    ),
    "checking unpaired two-way table - with NA" = plot_fn(
      ggplot2::msleep,
      conservation,
      vore
    ),
    "checking paired two-way table - without NA" = plot_fn(
      survey_data,
      `1st survey`,
      `2nd survey`,
      counts = Counts,
      paired = TRUE,
      ratio = c(0.4, 0.6)
    ),
    "checking paired two-way table - with NA" = plot_fn(
      survey_data_NA,
      `1st survey`,
      `2nd survey`,
      counts = Counts,
      paired = TRUE
    )
  )

  purrr::iwalk(cases, function(plot_call, title) {
    set.seed(123)
    vdiffr::expect_doppelganger(title, rlang::eval_tidy(plot_call))
  })
}

# the subtitle matches the `statsExpressions::contingency_table()` expression
expect_contingency_subtitle <- function(plot_fn) {
  set.seed(123)
  plot_subtitle <- extract_subtitle(plot_fn(
    ggplot2::msleep,
    x = conservation,
    y = vore,
    digits = 4L
  ))

  set.seed(123)
  stats_output <- suppressWarnings(statsExpressions::contingency_table(
    ggplot2::msleep,
    x = conservation,
    y = vore,
    digits = 4L
  ))

  expect_identical(plot_subtitle, stats_output$expression[[1L]])
}

# pairwise comparisons are returned only for unpaired two-way tables with 3+
# `x` levels, and respect `p.adjust.method`
expect_pairwise_comparisons_data <- function(plot_fn) {
  pairwise_data <- function(...) {
    set.seed(123)
    extract_stats(plot_fn(...))$pairwise_comparisons_data
  }

  holm_df <- pairwise_data(mtcars, cyl, am)
  expect_s3_class(holm_df, "tbl_df")
  expect_shape(holm_df, nrow = 3L)
  expect_contains(names(holm_df), c("group1", "group2", "p.value"))

  bonf_df <- pairwise_data(mtcars, cyl, am, p.adjust.method = "bonferroni")
  expect_shape(bonf_df, nrow = 3L)
  expect_false(identical(bonf_df$p.value.adj, holm_df$p.value.adj))

  expect_null(pairwise_data(mtcars, am, vs))
  expect_null(pairwise_data(mtcars, cyl))
  expect_null(pairwise_data(
    survey_data,
    `1st survey`,
    `2nd survey`,
    counts = Counts,
    paired = TRUE
  ))
}
