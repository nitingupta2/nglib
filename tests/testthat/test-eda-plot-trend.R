dfDates <- data.frame(day = as.Date(c("2020-01-05", "2020-01-20", "2020-02-03", "2020-05-09")),
                      y = c(1, 3, 10, 20))

test_that("eda_plot_trend builds", {
    expect_buildable(eda_plot_trend(ggplot2::txhousing, "year", "median"))
    expect_buildable(eda_plot_trend(ggplot2::economics, "date", "uempmed", dateUnit = "year"))
    expect_buildable(eda_plot_trend(mtcars, "wt", "am", event = 1, nBins = 6))
})

test_that("medians and counts use only rows with both features", {
    p <- eda_plot_trend(ggplot2::txhousing, "year", "median")
    expect_equal(p$data$x, 2000:2015)
    expect_equal(p$data$y[p$data$x == 2014], 150000)
    expect_equal(p$data$n[p$data$x == 2014], 552)
    expect_equal(p$data$y[p$data$x == 2015], 156750)
    expect_equal(p$data$n[p$data$x == 2015], 316)

    df <- data.frame(x = c(1, 1, 1, 2, NA, 3), y = c(5, 7, NA, 9, 100, NA))
    p <- eda_plot_trend(df, "x", "y")
    expect_equal(p$data$x, c(1, 2))
    expect_equal(p$data$n, c(2, 1))
    expect_equal(p$data$y, c(6, 9))
})

test_that("summaryFun chooses the median or the mean", {
    df <- data.frame(x = c(1, 1, 1, 2, 2, 2), y = c(0, 1, 11, 2, 3, 10))
    p <- eda_plot_trend(df, "x", "y")
    expect_equal(p$data$y, c(1, 3))
    expect_equal(as.character(p$labels$y), "Median of y")
    p <- eda_plot_trend(df, "x", "y", summaryFun = "mean")
    expect_equal(p$data$y, c(4, 5))
    expect_equal(as.character(p$labels$y), "Mean of y")
    expect_error(eda_plot_trend(df, "x", "y", summaryFun = "max"))
})

test_that("periods with no rows break the line and have no point", {
    p <- eda_plot_trend(dfDates, "day", "y")
    expect_equal(p$data$x, as.Date(paste0("2020-0", 1:5, "-01")))
    expect_equal(p$data$n, c(2, 1, 0, 0, 1))
    expect_equal(p$data$y, c(2, 10, NA, NA, 20))

    expect_no_warning(b <- ggplot2::ggplot_build(p))
    expect_equal(b$data[[1]]$y, c(2, 10, NA, NA, 20))
    expect_equal(b$data[[2]]$y, c(2, 10, 20))

    # 0 is not in the size legend
    sc <- b$plot$scales$get_scales("size")
    expect_equal(sc$get_limits(), c(1, 2))
    expect_equal(sc$get_breaks(), c(1, 2))
    expect_equal(sc$name, "rows")
})

test_that("every dateUnit groups dates at the start of the period", {
    trend <- function(unit) eda_plot_trend(dfDates, "day", "y", dateUnit = unit)$data
    expect_equal(nrow(trend("day")), 126)
    expect_equal(trend("day")$x[trend("day")$n > 0], dfDates$day)
    # Mondays
    expect_equal(trend("week")$x[trend("week")$n > 0],
                 as.Date(c("2019-12-30", "2020-01-20", "2020-02-03", "2020-05-04")))
    expect_equal(trend("month")$n, c(2, 1, 0, 0, 1))
    expect_equal(trend("quarter")$x, as.Date(c("2020-01-01", "2020-04-01")))
    expect_equal(trend("quarter")$n, c(3, 1))
    expect_equal(trend("year")$x, as.Date("2020-01-01"))
    expect_equal(trend("year")$y, 6.5)
    for(unit in c("day", "week", "month", "quarter", "year")) {
        expect_equal(sum(trend(unit)$n), 4)
        # a single period has a point and no message about the line
        p <- eda_plot_trend(dfDates[1, ], "day", "y", dateUnit = unit)
        expect_equal(nrow(p$data), 1)
        expect_length(p$layers, 1)
        expect_buildable(p)
    }
    expect_equal(as.character(eda_plot_trend(dfDates, "day", "y", dateUnit = "week")$labels$x), "day (by week)")
    expect_error(eda_plot_trend(dfDates, "day", "y", dateUnit = "hour"))
})

test_that("a yes/no target is plotted as a share from 0%", {
    df <- data.frame(x = rep(1:2, each = 4), y = c("no", "no", "no", "yes", "yes", "yes", "no", NA))
    p <- eda_plot_trend(df, "x", "y")
    expect_equal(p$data$y, c(1 / 4, 2 / 3))
    expect_equal(p$data$n, c(4, 3))
    expect_equal(as.character(p$labels$y), "Share with y = yes")
    sc <- ggplot2::ggplot_build(p)$layout$panel_scales_y[[1]]
    expect_equal(sc$get_limits(), c(0, 2 / 3))
    expect_equal(sc$labels(0.25), "25%")

    p <- eda_plot_trend(df, "x", "y", event = "no")
    expect_equal(p$data$y, c(3 / 4, 1 / 3))

    # also by date, with an empty period
    p <- eda_plot_trend(transform(dfDates, y = y > 5), "day", "y")
    expect_equal(p$data$y, c(0, 1, NA, NA, 1))
    expect_buildable(p)
})

test_that("a 0/1 target is a share only if `event` is given", {
    p <- eda_plot_trend(mtcars, "cyl", "am")
    expect_equal(p$data$y, as.vector(tapply(mtcars$am, mtcars$cyl, median)))
    expect_equal(as.character(p$labels$y), "Median of am")
    p <- eda_plot_trend(mtcars, "cyl", "am", event = 1)
    expect_equal(p$data$y, as.vector(tapply(mtcars$am, mtcars$cyl, mean)))
    expect_equal(as.character(p$labels$y), "Share with am = 1")
})

test_that("a numerical feature is binned only above nBins distinct values", {
    df <- data.frame(x = c(31:2, 1), y = 1:31)
    p <- eda_plot_trend(df, "x", "y", nBins = 31)
    expect_equal(p$data$x, 1:31)
    expect_equal(p$data$y, 31:1)
    expect_equal(as.character(p$labels$x), "x")
    expect_lte(nrow(eda_plot_trend(df, "x", "y")$data), 30)
})

test_that("bins have equal counts and sit at the median x", {
    df <- data.frame(x = (1:300)^2, y = 300:1)
    p <- eda_plot_trend(df[sample(300), ], "x", "y")
    expect_equal(p$data$n, rep(10, 30))
    bins <- rep(1:30, each = 10)
    expect_equal(p$data$x, as.vector(tapply(df$x, bins, median)))
    expect_equal(p$data$y, as.vector(tapply(df$y, bins, median)))
    expect_equal(as.character(p$labels$x), "x (30 bins)")

    # equal values are never split between bins
    df <- data.frame(x = c(rep(1, 60), 2:41), y = 1:100)
    p <- eda_plot_trend(df, "x", "y", nBins = 4)
    expect_equal(anyDuplicated(p$data$x), 0)
    expect_equal(sum(p$data$n), 100)
    expect_lt(nrow(p$data), 4)
})

test_that("the line and points are drawn as documented", {
    p <- eda_plot_trend(ggplot2::txhousing, "year", "median", yLabelsScale = scales::label_dollar())
    b <- ggplot2::ggplot_build(p)
    expect_true(all(b$data[[1]]$colour == "#F37735"))
    expect_true(all(b$data[[2]]$colour == "#F37735"))
    # the area of the points is proportional to the row count
    expect_equal((b$data[[2]]$size / max(b$data[[2]]$size))^2, p$data$n / max(p$data$n))
    expect_equal(p$scales$get_scales("y")$labels(1000), "$1,000")
    expect_equal(as.character(p$labels$title), "median v/s year")
})

test_that("legend breaks are whole numbers within the limits", {
    expect_equal(.count_breaks(c(1, 2)), c(1, 2))
    expect_equal(.count_breaks(c(5, 5)), 5)
    for(limits in list(c(1, 3), c(3, 4), c(316, 552), c(99, 101), c(1, 100000))) {
        vBreaks <- .count_breaks(limits)
        expect_gt(length(vBreaks), 0)
        expect_true(all(vBreaks >= limits[1] & vBreaks <= limits[2] & vBreaks == round(vBreaks)))
    }
})

test_that("eda_plot_trend rejects bad inputs", {
    df <- transform(dfDates, time = as.POSIXct(day), month = months(day), group = c("a", "b", "c", "a"), empty = NA_real_)
    expect_error(eda_plot_trend(df, "time", "y"), "convert it to Date first")
    expect_error(eda_plot_trend(df, "month", "y"), "`month` must be a Date or numerical column")
    expect_error(eda_plot_trend(transform(df, month = factor(month)), "month", "y"), "Date or numerical")
    expect_error(eda_plot_trend(df, "day", "group"), "exactly two distinct")
    expect_error(eda_plot_trend(df, "day", "y", event = 1), "0/1 column")
    expect_error(eda_plot_trend(df, "day", "empty"), "No rows have both")
    expect_error(eda_plot_trend(df, "nope", "y"), "Not in `dfInput`: `nope`")
    expect_error(eda_plot_trend(df, "day", "nope"), "Not in `dfInput`: `nope`")
})
