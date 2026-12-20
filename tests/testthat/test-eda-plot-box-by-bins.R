diamonds <- ggplot2::diamonds[seq(1, 53940, by = 20), ]

test_that("eda_plot_box_by_bins builds", {
    expect_buildable(eda_plot_box_by_bins(diamonds, "clarity", "price", "carat"))
    expect_buildable(eda_plot_box_by_bins(diamonds, "clarity", "price", "carat", yLog = TRUE,
                                          yLabelsScale = scales::label_dollar()))
    expect_buildable(eda_plot_box_by_bins(ggplot2::mpg, "drv", "hwy", "displ", nBins = 3))
})

test_that("bins are quantiles labelled with their ranges", {
    p <- eda_plot_box_by_bins(diamonds, "clarity", "price", "carat")
    expect_s3_class(p$facet, "FacetWrap")
    expect_equal(nlevels(p$data$bin), 4)

    breaks <- quantile(diamonds$carat, probs = seq(0, 1, 0.25), names = FALSE)
    bins <- cut(diamonds$carat, breaks, include.lowest = TRUE, labels = FALSE)
    expect_equal(as.integer(p$data$bin), bins)

    lo <- tapply(diamonds$carat, bins, min)
    hi <- tapply(diamonds$carat, bins, max)
    expect_equal(levels(p$data$bin),
                 paste0("carat: ", signif(lo, 3), "\u2013", signif(hi, 3)))
})

test_that("tied quantiles give fewer bins", {
    df <- data.frame(g = rep(c("a", "b"), 10), y = 1:20, z = c(rep(1, 15), 2:6))
    p <- eda_plot_box_by_bins(df, "g", "y", "z", nBins = 4)
    expect_lt(nlevels(p$data$bin), 4)
    expect_buildable(p)
})

test_that("categories keep ordered factor order, else order by median", {
    p <- eda_plot_box_by_bins(diamonds, "clarity", "price", "carat")
    expect_equal(levels(p$data$x), levels(diamonds$clarity))

    mpg <- ggplot2::mpg
    p <- eda_plot_box_by_bins(mpg, "class", "hwy", "displ")
    expect_equal(levels(p$data$x), levels(forcats::fct_reorder(mpg$class, mpg$hwy, median)))
})

test_that("log scale and titles follow the inputs", {
    p <- eda_plot_box_by_bins(diamonds, "clarity", "price", "carat", yLog = TRUE)
    expect_equal(p$scales$get_scales("y")$get_transformation()$name, "log-10")
    expect_equal(p$labels$title, "price by clarity within quantile bins of carat")
})

test_that("feature_bin must be numerical", {
    expect_error(eda_plot_box_by_bins(diamonds, "clarity", "price", "cut"), "numerical")
})

test_that("range labels show whole numbers in full", {
    # years have no thousands separator
    expect_equal(.range_labels(c(1872, 1961, 2000), c(1960, 1999, 2000)),
                 c("1872\u20131960", "1961\u20131999", "2000\u20132000"))
    expect_equal(.range_labels(c(326, 5324), c(5323, 18823)), c("326\u20135,323", "5,324\u201318,823"))
    expect_equal(.range_labels(c(0, 100000), c(90000, 2500000)), c("0\u201390,000", "100,000\u20132,500,000"))
    expect_equal(.range_labels(-1500, -20), "-1500\u2013-20")
})

test_that("range labels add decimals only to tell values apart", {
    expect_equal(.range_labels(c(0.2, 1.23456), c(1.23444, 5.01)), c("0.2\u20131.23", "1.23\u20135.01"))
    expect_equal(.range_labels(1.2341, 1.2349), "1.234\u20131.235")
    expect_equal(.range_labels(c(1.231, 1.2341), c(1.234, 1.2342)), c("1.231\u20131.234", "1.2341\u20131.2342"))
    expect_equal(.range_labels(1960.2, 1960.4), "1960.2\u20131960.4")
})

test_that("year bins are labelled with their years", {
    df <- data.frame(g = rep(c("a", "b"), 60), y = 1:120, year = 1891:2010)
    p <- eda_plot_box_by_bins(df, "g", "y", "year")
    expect_equal(levels(p$data$bin),
                 paste("year:", c("1891\u20131920", "1921\u20131950", "1951\u20131980", "1981\u20132010")))
})
