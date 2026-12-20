dfTitanic <- tidyr::uncount(as.data.frame(Titanic), Freq)

# one row per 0/1 value: k events out of n for each named group
make_groups <- function(k, n) {
    data.frame(g = rep(names(n), n),
               y = unlist(Map(function(ki, ni) rep(c(1, 0), c(ki, ni - ki)), k, n), use.names = FALSE))
}

row_of <- function(p, group) as.list(p$data[p$data$x == group, ])
axis_labels <- function(p) as.vector(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels())

test_that("eda_plot_rate builds", {
    expect_buildable(eda_plot_rate(dfTitanic, "Class", "Survived"))
    expect_buildable(eda_plot_rate(mtcars, "wt", "am", nBins = 3))
    expect_buildable(eda_plot_rate(tibble::as_tibble(mtcars), "cyl", "vs"))
})

test_that("rates match the Titanic counts", {
    p <- eda_plot_rate(dfTitanic, "Class", "Survived")
    expected <- list("1st" = c(203, 325), "2nd" = c(118, 285), "3rd" = c(178, 706), "Crew" = c(212, 885))
    expect_setequal(as.character(p$data$x), names(expected))
    for(g in names(expected)) {
        d <- row_of(p, g)
        expect_equal(c(d$n_event, d$n), expected[[g]])
        expect_equal(d$rate, expected[[g]][1] / expected[[g]][2])
    }
    expect_false(any(p$data$sparse))
    expect_null(p$labels$caption)
})

test_that("bars, overall line and axes are drawn as documented", {
    p <- eda_plot_rate(dfTitanic, "Class", "Survived")
    b <- ggplot2::ggplot_build(p)
    expect_true(all(b$data[[1]]$fill == "#00AEDB"))
    expect_equal(b$data[[2]]$yintercept, 711 / 2201)
    expect_equal(b$data[[2]]$linetype, "dashed")
    expect_equal(b$data[[3]]$ymin, p$data$lower)
    expect_equal(b$data[[3]]$ymax, p$data$upper)
    expect_s3_class(p$coordinates, "CoordFlip")

    expect_equal(axis_labels(p), c("Crew (885)", "3rd (706)", "2nd (285)", "1st (325)"))
    expect_equal(as.character(p$labels$y), "Share with Survived = Yes")
    expect_equal(as.character(p$labels$x), "Class")
    expect_equal(p$scales$get_scales("y")$labels(0.25), "25%")
    expect_match(p$labels$subtitle, "32.3%", fixed = TRUE)
})

test_that("intervals match prop.test() without continuity correction", {
    k <- c(a = 0, b = 12, c = 7, d = 1, e = 450, f = 0, g = 1)
    n <- c(a = 12, b = 12, c = 20, d = 40, e = 1000, f = 1, g = 1)
    p <- eda_plot_rate(make_groups(k, n), "g", "y")
    for(g in names(n)) {
        d <- row_of(p, g)
        ci <- suppressWarnings(prop.test(k[[g]], n[[g]], correct = FALSE))$conf.int
        expect_equal(c(d$lower, d$upper), as.vector(ci), info = g)
    }
    expect_true(all(p$data$lower >= 0 & p$data$upper <= 1))
})

test_that("the default event is the last level or the larger value", {
    y <- c(0, 1, 1, 1, NA)
    expect_default <- function(y, event) {
        p <- eda_plot_rate(data.frame(g = "a", y = y), "g", "y")
        expect_equal(as.character(p$labels$y), paste("Share with y =", event))
        expect_equal(p$data$rate, 0.75)
    }
    expect_default(y, "1")
    expect_default(as.integer(y), "1")
    expect_default(y == 1, "TRUE")
    expect_default(ifelse(y == 1, "yes", "no"), "yes")
    expect_default(factor(y, labels = c("no", "yes")), "yes")
    # "yes" is the smaller value but the last level
    expect_default(factor(ifelse(y == 1, "a_yes", "no"), levels = c("no", "a_yes")), "a_yes")
    # unused levels don't count
    expect_default(factor(ifelse(y == 1, "yes", "no"), levels = c("no", "yes", "maybe")), "yes")
    # a missing value stored as a level is still missing
    expect_default(addNA(factor(y, labels = c("no", "yes"))), "yes")
})

test_that("a factor listing the event first needs `event`", {
    df <- transform(dfTitanic, Survived = factor(Survived, levels = c("Yes", "No")))
    p <- eda_plot_rate(df, "Class", "Survived")
    expect_equal(as.character(p$labels$y), "Share with Survived = No")
    expect_equal(row_of(p, "1st")$rate, 122 / 325)

    p <- eda_plot_rate(df, "Class", "Survived", event = "Yes")
    expect_equal(as.character(p$labels$y), "Share with Survived = Yes")
    expect_equal(p$data, eda_plot_rate(dfTitanic, "Class", "Survived")$data)
})

test_that("`event` can be given as a value of the column's own type", {
    expect_equal(row_of(eda_plot_rate(mtcars, "cyl", "am", event = 0), "8")$n_event, 12)
    df <- transform(mtcars, am = am == 1)
    expect_equal(row_of(eda_plot_rate(df, "cyl", "am", event = FALSE), "8")$n_event, 12)
})

test_that("categories are ordered by rate, ordered factors keep their order", {
    p <- eda_plot_rate(dfTitanic, "Class", "Survived")
    expect_equal(levels(p$data$x), c("Crew", "3rd", "2nd", "1st"))

    df <- transform(dfTitanic, Class = factor(Class, levels = c("2nd", "Crew", "1st", "3rd"), ordered = TRUE))
    p <- eda_plot_rate(df, "Class", "Survived")
    expect_equal(levels(p$data$x), c("2nd", "Crew", "1st", "3rd"))
    expect_equal(axis_labels(p), c("2nd (285)", "Crew (885)", "1st (325)", "3rd (706)"))
})

test_that("a numerical feature with few values is treated as categories", {
    p <- eda_plot_rate(mtcars, "cyl", "am")
    expect_equal(levels(p$data$x), c("8", "6", "4"))
    # exactly nBins distinct values are not binned, one more is
    expect_setequal(levels(eda_plot_rate(mtcars, "carb", "am", nBins = 6)$data$x), c(1:4, 6, 8))
    expect_match(levels(eda_plot_rate(mtcars, "carb", "am", nBins = 5)$data$x), "\u2013")
})

test_that("a numerical feature with many values is cut into quantile bins", {
    p <- eda_plot_rate(mtcars, "wt", "am", nBins = 4)
    bins <- cut(mtcars$wt, quantile(mtcars$wt), include.lowest = TRUE, labels = FALSE)
    lo <- tapply(mtcars$wt, bins, min)
    hi <- tapply(mtcars$wt, bins, max)
    expect_equal(levels(p$data$x), paste0(signif(lo, 3), "\u2013", signif(hi, 3)))
    expect_equal(p$data$n, as.vector(table(bins)))
    expect_equal(p$data$rate, as.vector(tapply(mtcars$am, bins, mean)))
})

test_that("tied quantiles give fewer bins", {
    # the quartiles of carb are 1, 2, 2, 4 and 8
    p <- eda_plot_rate(mtcars, "carb", "am", nBins = 4)
    expect_equal(levels(p$data$x), c("1\u20132", "3\u20134", "6\u20138"))
    expect_equal(p$data$n, c(17, 13, 2))
    expect_equal(p$data$n_event, c(8, 3, 2))
    expect_buildable(p)
})

test_that("small groups are grey and counted in the caption", {
    df <- make_groups(k = c(a = 5, b = 9, c = 5), n = c(a = 20, b = 9, c = 10))
    p <- eda_plot_rate(df, "g", "y")
    expect_equal(as.character(p$data$x[p$data$sparse]), "b")
    expect_equal(p$labels$caption, "1 of 3 groups have fewer than 10 rows (grey)")
    b <- ggplot2::ggplot_build(p)$data
    expect_equal(b[[1]]$fill, ifelse(p$data$sparse, "grey85", "#00AEDB"))
    # they still count towards the overall rate
    expect_equal(b[[2]]$yintercept, 19 / 39)

    p <- eda_plot_rate(df, "g", "y", minCount = 1)
    expect_false(any(p$data$sparse))
    expect_null(p$labels$caption)
    expect_buildable(eda_plot_rate(df, "g", "y", minCount = 100))
})

test_that("missing feature_x values get their own bar at the bottom", {
    df <- rbind(make_groups(k = c(a = 5, b = 10), n = c(a = 20, b = 20)),
                data.frame(g = NA, y = rep(1, 12)))
    p <- eda_plot_rate(df, "g", "y")
    expect_equal(levels(p$data$x), c("(missing)", "a", "b"))
    expect_equal(row_of(p, "(missing)")$n, 12)
    expect_equal(axis_labels(p), c("(missing) (12)", "a (20)", "b (20)"))
    expect_equal(ggplot2::ggplot_build(p)$data[[2]]$yintercept, 27 / 52)

    # also for NA stored as a factor level, and for binned features
    expect_equal(eda_plot_rate(transform(df, g = addNA(factor(g))), "g", "y")$data, p$data)
    air <- transform(airquality, hot = Temp > 80)
    p <- eda_plot_rate(air, "Ozone", "hot", nBins = 3)
    expect_equal(nlevels(p$data$x), 4)
    expect_equal(levels(p$data$x)[1], "(missing)")
    expect_equal(row_of(p, "(missing)")$n, sum(is.na(airquality$Ozone)))
})

test_that("rows with a missing target are dropped and counted", {
    df <- make_groups(k = c(a = 5, b = 3), n = c(a = 20, b = 6))
    dfNA <- rbind(df, data.frame(g = c("a", "b", "only_missing"), y = NA))
    p <- eda_plot_rate(dfNA, "g", "y")
    expect_equal(p$data, eda_plot_rate(df, "g", "y")$data)
    expect_equal(p$labels$caption,
                 "1 of 2 groups have fewer than 10 rows (grey); 3 rows with missing y dropped")
})

test_that("eda_plot_rate rejects bad inputs", {
    expect_error(eda_plot_rate(dfTitanic, "Survived", "Class"), "exactly two distinct non-missing values, not 4")
    df <- data.frame(g = "a", y = factor(c("no", "maybe", "yes")), one = TRUE, none = NA, count = 1:3)
    expect_error(eda_plot_rate(df, "g", "y"), "not 3")
    expect_error(eda_plot_rate(df, "g", "one"), "not 1")
    expect_error(eda_plot_rate(df, "g", "none"), "not 0")
    expect_error(eda_plot_rate(df, "g", "count"), "0/1 column")
    expect_error(eda_plot_rate(df, "g", "nope"), "`nope` must be")
    expect_error(eda_plot_rate(dfTitanic, "nope", "Survived"), "`nope` is not a column")
    expect_error(eda_plot_rate(dfTitanic, "Class", "Survived", event = "yes"), "\"No\" or \"Yes\"")
    expect_error(eda_plot_rate(dfTitanic, "Class", "Survived", event = c("No", "Yes")), "`event` must be")
    expect_error(eda_plot_rate(dfTitanic, "Class", "Survived", event = NA), "`event` must be")
})
