mpg <- ggplot2::mpg
diamonds <- ggplot2::diamonds[seq(1, 53940, by = 20), ]

test_that("univariate plots build", {
    expect_buildable(eda_plot_histograms(mtcars, c("mpg", "wt", "disp")))
    expect_buildable(eda_plot_histograms(mtcars, "mpg", eda_plot_density = TRUE))
    expect_buildable(eda_plot_column(mpg, "class"))
    expect_buildable(eda_plot_column(diamonds, "cut"))
    expect_buildable(eda_plot_missing_counts(airquality))
    expect_buildable(eda_plot_missing_values(airquality, plotTitle = "NAs"))
    expect_buildable(eda_plot_normal_qq(mtcars, "mpg"))
})

test_that("histogram titles and log scale follow the inputs", {
    p <- eda_plot_histograms(diamonds, "price", xLog = TRUE)
    expect_equal(p$labels$title, "Distribution of price (log scale)")
    expect_equal(p$scales$get_scales("x")$get_transformation()$name, "log-10")

    p <- eda_plot_histograms(mtcars, c("mpg", "wt"), plotTitle = "Two")
    expect_equal(p$labels$title, "Two")
    expect_s3_class(p$facet, "FacetWrap")
})

test_that("eda_plot_column orders unordered categories by count", {
    p <- eda_plot_column(mpg, "class")
    expect_equal(levels(p$data$x), names(sort(table(mpg$class))))
})

test_that("eda_plot_missing_counts reports a complete dataset", {
    expect_message(res <- eda_plot_missing_counts(mtcars), "No missing values")
    expect_null(res)
})

test_that("eda_plot_missing_counts counts NAs by feature", {
    p <- eda_plot_missing_counts(airquality)
    expect_equal(as.character(p$data$feature), c("Ozone", "Solar.R"))
    expect_equal(p$data$na_count, c(37, 7))
    expect_equal(unname(p$data$feature_class), c("integer", "integer"))
})

test_that("bivariate plots build", {
    expect_buildable(eda_plot_scatter(mtcars, c("wt", "disp"), "mpg"))
    expect_buildable(eda_plot_scatter(mtcars, "wt", "mpg", add_lm = FALSE, xLog = TRUE, yLog = TRUE))
    expect_buildable(eda_plot_box(mpg, "class", "hwy"))
    expect_buildable(eda_plot_box(diamonds, "cut", "price", yLog = TRUE))
    expect_buildable(eda_plot_bar(mpg, "class", "hwy"))
    expect_buildable(suppressMessages(eda_plot_density(mpg, "drv", "hwy")))
    expect_buildable(suppressMessages(eda_plot_density(diamonds, "cut", "price", xLog = TRUE)))
    expect_buildable(eda_plot_stacked_bar(mpg, "class", "drv"))
})

test_that("eda_plot_scatter labels a single feature", {
    p <- eda_plot_scatter(mtcars, "wt", "mpg")
    expect_equal(p$labels$title, "Scatterplot of mpg v/s wt")
    expect_equal(p$labels$x, "wt")
    expect_length(p$layers, 2)
})

test_that("box and bar plots order categories by median", {
    medians <- tapply(mpg$hwy, mpg$class, median)
    expected <- levels(forcats::fct_reorder(mpg$class, mpg$hwy, median))
    expect_equal(levels(eda_plot_box(mpg, "class", "hwy")$data$x), expected)
    expect_equal(levels(eda_plot_bar(mpg, "class", "hwy")$data$x), expected)
    expect_false(is.unsorted(medians[expected]))
})

test_that("ordered factors keep their order", {
    p <- eda_plot_box(diamonds, "cut", "price")
    expect_equal(levels(p$data$x), levels(diamonds$cut))
})

# Drawn segment lengths as a bar-by-fill matrix, without dimnames
stacked_bar_shares <- function(p) {
    b <- ggplot2::ggplot_build(p)$data[[1]]
    fills <- quant_pal("metro")(nlevels(p$data$y))
    shares <- tapply(b$ymax - b$ymin,
                     list(factor(as.integer(b$x)), factor(b$fill, levels = fills)), sum)
    shares[is.na(shares)] <- 0
    unname(shares)
}

test_that("stacked bar segments are the shares within each bar", {
    # Both groups are 90% yes, so the size of a fill category must not matter
    df <- data.frame(g = rep(c("g1", "g2"), each = 100),
                     f = rep(rep(c("yes", "no"), c(90, 10)), 2))
    expect_equal(stacked_bar_shares(eda_plot_stacked_bar(df, "g", "f")),
                 rbind(c(0.1, 0.9), c(0.1, 0.9)))

    expect_shares <- function(df, cat1, cat2) {
        expected <- prop.table(table(df[[cat1]], df[[cat2]]), 1)
        expect_equal(stacked_bar_shares(eda_plot_stacked_bar(df, cat1, cat2)),
                     unname(unclass(expected)), ignore_attr = TRUE)
    }
    expect_shares(mpg, "class", "drv")
    expect_shares(diamonds, "clarity", "cut")
    expect_shares(mtcars, "cyl", "gear")
})

test_that("stacked bar shows missing fill values in grey", {
    df <- data.frame(g = rep("a", 4), f = c("u", "u", "v", NA))
    b <- ggplot2::ggplot_build(eda_plot_stacked_bar(df, "g", "f"))$data[[1]]
    expect_equal((b$ymax - b$ymin)[b$fill %in% "grey85"], 0.25)
})

test_that("stacked bar treats a numeric feature as categories", {
    p <- eda_plot_stacked_bar(mtcars, "cyl", "gear")
    expect_equal(levels(p$data$x), c("4", "6", "8"))
    expect_equal(p$labels$y, "Proportion")
})

test_that("multivariate plots build", {
    expect_buildable(eda_plot_scatter_cat(mpg, "displ", "hwy", "drv"))
    expect_buildable(eda_plot_scatter_cat(diamonds, "carat", "price", "cut", xLog = TRUE, yLog = TRUE))
    expect_buildable(eda_plot_scatter_cat_facets(mpg, "displ", "hwy", "drv"))
    expect_buildable(eda_plot_scatter_cat_facets(mpg, "displ", "hwy", "drv", overlayAllPoints = FALSE))
    expect_buildable(eda_plot_heatmap(diamonds, "cut", "color", "price"))
    expect_buildable(eda_plot_correlation_matrix(mtcars, outlineVar = "mpg"))
})

test_that("two-level categories use the heatmap palette", {
    df <- data.frame(x = 1:4, y = c(1, 2, 3, 4), z = c("a", "a", "b", "b"))
    b <- ggplot2::ggplot_build(eda_plot_scatter_cat(df, "x", "y", "z"))$data[[1]]
    expect_setequal(unique(b$colour), get_palettes()$heatmap)
})

test_that("eda_plot_heatmap summarises medians per cell", {
    p <- eda_plot_heatmap(mpg, "drv", "year", "hwy")
    expect_equal(nrow(p$data), length(unique(paste(mpg$drv, mpg$year))))
    cell <- p$data$z[p$data$x == "f" & p$data$y == "1999"]
    expect_equal(cell, median(mpg$hwy[mpg$drv == "f" & mpg$year == 1999]))
})

test_that("eda_plot_heatmap counts rows and greys out sparse cells", {
    p <- eda_plot_heatmap(mpg, "class", "drv", "hwy", minCount = 10)
    counts <- table(paste(mpg$class, mpg$drv))
    expect_equal(as.vector(counts[paste(p$data$x, p$data$y)]), p$data$n)
    expect_equal(p$data$sparse, p$data$n < 10)
    expect_equal(p$data$z_fill, ifelse(p$data$n < 10, NA, p$data$z))
    expect_equal(p$labels$caption,
                 paste(sum(p$data$n < 10), "of", nrow(p$data), "cells have fewer than 10 rows (grey)"))

    b <- ggplot2::ggplot_build(p)$data
    expect_true(all(b[[1]]$fill[p$data$sparse] == "grey85"))
    expect_false(any(b[[1]]$fill[!p$data$sparse] == "grey85"))
    expect_equal(as.integer(b[[2]]$label), p$data$n)
    expect_true(all(b[[2]]$colour[p$data$sparse] == "grey40"))
})

test_that("sparse cells are left out of the color scale", {
    df <- data.frame(a = c(rep("x", 20), "y"), b = "k", v = c(1:20, 1000))
    p <- eda_plot_heatmap(df, "a", "b", "v")
    sc <- ggplot2::ggplot_build(p)$plot$scales$get_scales("fill")
    expect_equal(sc$get_limits(), c(10.5, 10.5))
})

test_that("eda_plot_heatmap options turn off greying and counts", {
    p <- eda_plot_heatmap(mpg, "class", "drv", "hwy", minCount = 1, showCounts = FALSE)
    expect_false(any(p$data$sparse))
    expect_null(p$labels$caption)
    expect_length(p$layers, 1)
    expect_buildable(p)

    expect_buildable(eda_plot_heatmap(mpg, "class", "drv", "hwy", minCount = 1000))
})
