test_that("eda_plot_target_correlations builds", {
    expect_buildable(eda_plot_target_correlations(mtcars, "mpg"))
    expect_buildable(eda_plot_target_correlations(ggplot2::mpg, "hwy", method = "spearman"))
    expect_buildable(eda_plot_target_correlations(airquality, "Ozone", plotTitle = "Ozone"))
})

test_that("correlations match cor() and are sorted by value", {
    p <- eda_plot_target_correlations(mtcars, "mpg")
    expected <- cor(mtcars[-1], mtcars$mpg)[, 1]
    expect_equal(nrow(p$data), ncol(mtcars) - 1)
    expect_equal(p$data$correlation, unname(expected[as.character(p$data$feature)]))
    expect_equal(levels(p$data$feature), names(sort(expected)))
    expect_equal(p$labels$title, "Pearson correlation with mpg")
})

test_that("spearman correlations use ranks", {
    p <- eda_plot_target_correlations(mtcars, "mpg", method = "spearman")
    expected <- cor(mtcars[-1], mtcars$mpg, method = "spearman")[, 1]
    expect_equal(p$data$correlation, unname(expected[as.character(p$data$feature)]))
    expect_equal(p$labels$title, "Spearman correlation with mpg")
})

test_that("correlations use pairwise-complete observations", {
    p <- eda_plot_target_correlations(airquality, "Ozone")
    solar <- p$data$correlation[p$data$feature == "Solar.R"]
    expect_equal(solar, cor(airquality$Ozone, airquality$Solar.R, use = "complete.obs"))
})

test_that("bars are colored by sign with the heatmap palette", {
    b <- ggplot2::ggplot_build(eda_plot_target_correlations(mtcars, "mpg"))$data[[1]]
    vHeatmap <- get_palettes()$heatmap
    expect_true(all(b$fill[b$y > 0] == vHeatmap[1]))
    expect_true(all(b$fill[b$y < 0] == vHeatmap[2]))

    # a single sign still gets its own color
    b <- ggplot2::ggplot_build(eda_plot_target_correlations(mtcars, "mpg", nTop = 2))$data[[1]]
    expect_true(all(b$y < 0))
    expect_true(all(b$fill == vHeatmap[2]))
})

test_that("minAbsCor and nTop filter features", {
    p <- eda_plot_target_correlations(mtcars, "mpg", minAbsCor = 0.8)
    expect_setequal(as.character(p$data$feature), c("wt", "cyl", "disp"))

    p <- eda_plot_target_correlations(mtcars, "mpg", nTop = 4)
    expect_setequal(as.character(p$data$feature), c("wt", "cyl", "disp", "hp"))
})

test_that("eda_plot_target_correlations handles bad inputs", {
    expect_error(eda_plot_target_correlations(ggplot2::mpg, "class"), "numerical")
    expect_error(eda_plot_target_correlations(data.frame(y = 1:3, z = letters[1:3]), "y"), "no other")
    expect_message(res <- eda_plot_target_correlations(mtcars, "mpg", minAbsCor = 0.99), "No features")
    expect_null(res)
})

test_that("a two-level target is converted to 0/1", {
    values <- function(p) setNames(p$data$correlation, as.character(p$data$feature))
    expected <- values(eda_plot_target_correlations(mtcars, "am"))
    expect_equal(round(expected[c("gear", "drat", "wt")], 3), c(gear = 0.794, drat = 0.713, wt = -0.692))

    for(am in list(factor(mtcars$am), as.character(mtcars$am), mtcars$am == 1)) {
        df <- mtcars
        df$am <- am
        p <- eda_plot_target_correlations(df, "am")
        expect_equal(values(p), expected)
        event <- if(is.logical(am)) "TRUE" else "1"
        expect_equal(as.character(p$labels$title), paste("Pearson correlation with am =", event))
        expect_buildable(p)
    }

    p <- eda_plot_target_correlations(transform(mtcars, am = factor(am)), "am", method = "spearman")
    expect_equal(values(p), values(eda_plot_target_correlations(mtcars, "am", method = "spearman")))
})

test_that("choosing the other event flips the signs", {
    values <- function(p) setNames(p$data$correlation, as.character(p$data$feature))[c("gear", "drat", "wt")]
    df <- transform(mtcars, am = factor(am, labels = c("automatic", "manual")))
    p <- eda_plot_target_correlations(df, "am", event = "automatic")
    expect_equal(values(p), -values(eda_plot_target_correlations(df, "am")))
    expect_equal(as.character(p$labels$title), "Pearson correlation with am = automatic")

    # a numerical 0/1 target only names an event that is given
    expect_equal(as.character(eda_plot_target_correlations(mtcars, "am")$labels$title), "Pearson correlation with am")
    p <- eda_plot_target_correlations(mtcars, "am", event = 0)
    expect_equal(values(p), -values(eda_plot_target_correlations(mtcars, "am")))
    expect_equal(as.character(p$labels$title), "Pearson correlation with am = 0")
})

test_that("missing values of a two-level target stay missing", {
    df <- transform(mtcars, am = factor(am))
    df$am[c(1, 5, 20)] <- NA
    p <- eda_plot_target_correlations(df, "am")
    expect_equal(p$data$correlation[p$data$feature == "wt"], cor(mtcars$wt[-c(1, 5, 20)], mtcars$am[-c(1, 5, 20)]))
})

test_that("targets without two values and unknown events are errors", {
    df <- transform(mtcars, cyl = factor(cyl), one = "a", am = factor(am))
    expect_error(eda_plot_target_correlations(df, "cyl"), "numerical")
    expect_error(eda_plot_target_correlations(df, "one"), "numerical")
    expect_error(eda_plot_target_correlations(df, "nope"), "numerical")
    expect_error(eda_plot_target_correlations(df, "am", event = "yes"), "`event` must be one of")
    expect_error(eda_plot_target_correlations(mtcars, "mpg", event = 1), "0/1 column")
})
