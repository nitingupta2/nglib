# 13 rows by month from January to June 2020; April has no rows
dfMix <- data.frame(day = as.Date(c("2020-01-03", "2020-01-09", "2020-01-20", "2020-02-02", "2020-02-14",
                                    "2020-03-01", "2020-03-05", "2020-03-09", "2020-03-15",
                                    "2020-05-01", "2020-06-02", "2020-06-03", NA)),
                    g = c("a", "a", "b", "a", "b", "a", "a", "a", "b", "b", "a", "b", "b"))

layer_classes <- function(p) vapply(p$layers, function(l) class(l$geom)[1], character(1), USE.NAMES = FALSE)

test_that("eda_plot_composition builds", {
    expect_buildable(eda_plot_composition(dfMix, "day", "g"))
    expect_buildable(eda_plot_composition(dfMix, "day", "g", shares = FALSE, geomType = "area"))
    expect_buildable(eda_plot_composition(ggplot2::mpg, "year", "class", shares = FALSE))
    expect_buildable(eda_plot_composition(ggplot2::mpg, "displ", "drv", nBins = 20))
})

test_that("counts and shares are per period, without empty periods", {
    p <- eda_plot_composition(dfMix, "day", "g", minCount = 1)
    expect_named(p$data, c("x", "category", "n", "share", "n_period", "thin"))
    expect_equal(unique(p$data$x), as.Date(c("2020-01-01", "2020-02-01", "2020-03-01", "2020-05-01", "2020-06-01")))
    a <- p$data[p$data$category == "a", ]
    expect_equal(a$n, c(2, 1, 3, 0, 1))
    expect_equal(a$n_period, c(3, 2, 4, 1, 2))
    expect_equal(a$share, c(2 / 3, 1 / 2, 3 / 4, 0, 1 / 2))
    expect_equal(as.vector(tapply(p$data$share, p$data$x, sum)), rep(1, 5))
    # the row with a missing date is dropped
    expect_equal(sum(p$data$n), 12)
    expect_equal(as.character(p$labels$caption), "1 periods with no rows left out")
    expect_equal(as.character(p$labels$y), "Share of rows")
    expect_equal(p$scales$get_scales("y")$labels(0.5), "50%")

    p <- eda_plot_composition(ggplot2::mpg, "year", "class", shares = FALSE, minShare = 0)
    expect_equal(as.character(p$labels$y), "Rows")
    # numerical columns have a tick each
    expect_equal(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_breaks(), c(1999, 2008))
    counts <- table(ggplot2::mpg$class, ggplot2::mpg$year)
    for(i in seq_len(nrow(p$data))) {
        expect_equal(p$data$n[i], counts[as.character(p$data$category[i]), as.character(p$data$x[i])])
    }
})

test_that("the geometry follows the number of periods", {
    expect_equal(layer_classes(eda_plot_composition(dfMix, "day", "g", minCount = 1)), "GeomCol")
    # 14 months, the last with only 3 rows
    df <- data.frame(day = as.Date("2020-01-01") + 0:399, g = rep(c("a", "b"), 200))
    expect_equal(layer_classes(eda_plot_composition(df, "day", "g", minCount = 1)), "GeomArea")
    expect_equal(layer_classes(eda_plot_composition(df, "day", "g", minCount = 1, geomType = "column")), "GeomCol")
    expect_equal(layer_classes(eda_plot_composition(dfMix, "day", "g", minCount = 1, geomType = "area")), "GeomArea")

    # stacked to 1 with shares, to the period's rows with counts
    b <- ggplot2::ggplot_build(eda_plot_composition(df, "day", "g"))$data[[1]]
    expect_equal(max(b$ymax), 1)
    b <- ggplot2::ggplot_build(eda_plot_composition(dfMix, "day", "g", shares = FALSE))$data[[1]]
    expect_equal(as.vector(tapply(b$ymax, b$x, max)), c(3, 2, 4, 1, 2))
})

test_that("the largest category is stacked at the bottom, ordered factors keep their order", {
    df <- data.frame(x = rep(1:2, 50), g = rep(c("small", "big", "mid"), c(20, 50, 30)))
    p <- eda_plot_composition(df, "x", "g")
    expect_equal(levels(p$data$category), c("small", "mid", "big"))
    b <- ggplot2::ggplot_build(p)$data[[1]]
    big <- b[b$group == 3, ]
    expect_true(all(big$ymin == 0))

    df$g <- factor(df$g, levels = c("small", "mid", "big"), ordered = TRUE)
    expect_equal(levels(eda_plot_composition(df, "x", "g")$data$category), c("big", "mid", "small"))
})

test_that("rare categories are grouped into Other, missing ones kept apart", {
    df <- data.frame(x = rep(1:4, 25), g = rep(c("a", "b", "c", "d", NA), c(50, 44, 3, 2, 1)))
    p <- eda_plot_composition(df, "x", "g")
    expect_equal(levels(p$data$category), c("(missing)", "Other", "b", "a"))
    expect_match(p$labels$caption, "Other: 2 categories with less than 5% of rows each", fixed = TRUE)
    # groups follow the levels; the largest category has the first color
    b <- ggplot2::ggplot_build(p)$data[[1]]
    expect_equal(unique(b$fill[order(b$group)]), c("grey80", "grey60", rev(get_palettes()$heatmap)))

    p <- eda_plot_composition(df, "x", "g", minShare = 0)
    expect_equal(levels(p$data$category), c("(missing)", "d", "c", "b", "a"))
})

test_that("periods with few rows are faded when showing shares", {
    p <- eda_plot_composition(dfMix, "day", "g", minCount = 3)
    expect_equal(layer_classes(p), c("GeomCol", "GeomRect"))
    expect_equal(p$data$thin, p$data$n_period < 3)
    expect_equal(as.character(p$labels$caption),
                 "3 of 5 periods have fewer than 3 rows (faded); 1 periods with no rows left out")
    expect_s3_class(p$layers[[2]]$data$xmin, "Date")
    expect_buildable(p)

    # each faded band reaches halfway to the neighbouring periods
    df <- data.frame(x = c(1, 2, 2, 3, 3, 4), g = c("a", "a", "b", "a", "b", "a"))
    p <- eda_plot_composition(df, "x", "g", minCount = 2)
    expect_equal(as.data.frame(p$layers[[2]]$data), data.frame(xmin = c(0.5, 3.5), xmax = c(1.5, 4.5)))

    expect_length(eda_plot_composition(dfMix, "day", "g", minCount = 1)$layers, 1)
    p <- eda_plot_composition(dfMix, "day", "g", shares = FALSE, minCount = 3)
    expect_length(p$layers, 1)
    expect_equal(as.character(p$labels$caption), "1 periods with no rows left out")
})

test_that("eda_plot_composition rejects bad inputs", {
    df <- transform(dfMix, time = as.POSIXct(day), month = months(day))
    expect_error(eda_plot_composition(df, "time", "g"), "convert it to Date first")
    expect_error(eda_plot_composition(df, "month", "g"), "Date or numerical")
    expect_error(eda_plot_composition(df, "day", "nope"), "Not in `dfInput`: `nope`")
    expect_error(eda_plot_composition(transform(df, day = as.Date(NA)), "day", "g"), "no non-missing values")
    expect_error(eda_plot_composition(df, "day", "g", geomType = "pie"))
})
