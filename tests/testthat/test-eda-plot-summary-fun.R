dfTitanic <- tidyr::uncount(as.data.frame(Titanic), Freq)
dfTitanic$survived <- as.integer(dfTitanic$Survived == "Yes")

test_that("eda_plot_bar can use the mean, e.g. for a 0/1 column", {
    expect_no_message(p <- eda_plot_bar(dfTitanic, "Sex", "survived", summaryFun = "mean"))
    expect_equal(as.character(p$data$x), c("Male", "Female"))
    expect_equal(p$data$median_x, c(367 / 1731, 344 / 470))
    expect_equal(round(p$data$median_x, 3), c(0.212, 0.732))
    expect_equal(as.character(p$labels$y), "Mean survived")
    expect_buildable(p)

    p <- eda_plot_bar(ggplot2::mpg, "class", "hwy")
    expect_named(p$data, c("x", "median_x"))
    expect_equal(as.character(p$labels$y), "Median hwy")
})

test_that("categories are ordered by the chosen summary", {
    # a has the larger mean, b the larger median
    df <- data.frame(g = rep(c("a", "b"), each = 3), h = "k", v = c(1, 2, 30, 4, 5, 6))
    expect_equal(levels(eda_plot_bar(df, "g", "v")$data$x), c("a", "b"))
    expect_equal(levels(eda_plot_bar(df, "g", "v", summaryFun = "mean")$data$x), c("b", "a"))
    for(features in list(c("g", "h"), c("h", "g"))) {
        axis <- if(features[1] == "g") "x" else "y"
        p <- eda_plot_heatmap(df, features[1], features[2], "v")
        expect_equal(levels(p$data[[axis]]), c("a", "b"))
        p <- eda_plot_heatmap(df, features[1], features[2], "v", summaryFun = "mean")
        expect_equal(levels(p$data[[axis]]), c("b", "a"))
    }
})

test_that("eda_plot_heatmap can use the mean, e.g. for a 0/1 column", {
    expect_no_message(p <- eda_plot_heatmap(dfTitanic, "Sex", "Class", "survived", summaryFun = "mean"))
    expect_named(p$data, c("x", "y", "z", "n", "sparse", "z_fill"))
    cell <- p$data[p$data$x == "Female" & p$data$y == "3rd", ]
    expect_equal(cell$z, 90 / 196)
    expect_equal(round(cell$z, 3), 0.459)
    expect_equal(as.character(p$labels$title), "Heatmap of mean survived w.r.t. Sex and Class")
    expect_equal(p$scales$get_scales("fill")$name, "Mean survived")
    expect_buildable(p)

    p <- eda_plot_heatmap(ggplot2::mpg, "class", "drv", "hwy")
    expect_equal(as.character(p$labels$title), "Heatmap of median hwy w.r.t. class and drv")
    expect_equal(p$scales$get_scales("fill")$name, "Median hwy")
})

test_that("the median of a yes/no column gives a message", {
    bar <- function(v, ...) eda_plot_bar(data.frame(g = c("a", "b"), v = v), "g", "v", ...)
    heat <- function(v, ...) eda_plot_heatmap(data.frame(g = c("a", "b"), h = "k", v = v), "g", "h", "v", ...)
    for(f in list(bar, heat)) {
        for(v in list(c(0, 1, 1, 1), c(0L, 1L, NA, 1L), c(TRUE, FALSE, TRUE, TRUE))) {
            expect_message(p <- f(v), "median hides the rate.*summaryFun = \"mean\"")
            expect_buildable(p)
            expect_no_message(p <- f(v, summaryFun = "mean"))
            expect_buildable(p)
        }
        expect_no_message(f(c(0, 1, 2, 3)))
        expect_no_message(f(c(0.2, 1, 0, 1)))
        expect_error(f(1:4, summaryFun = "max"))
    }
})
