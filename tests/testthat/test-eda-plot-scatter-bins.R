# rows in the drawn tiles of each panel; tiles cut off by the limits have NA edges
drawn_rows <- function(p) {
    b <- suppressWarnings(ggplot2::ggplot_build(p))$data[[1]]
    b <- b[!is.na(b$xmin) & !is.na(b$xmax) & !is.na(b$ymin) & !is.na(b$ymax), ]
    as.vector(tapply(b$count, b$PANEL, sum))
}

layer_classes <- function(p) vapply(p$layers, function(l) class(l$geom)[1], character(1), USE.NAMES = FALSE)

test_that("eda_plot_scatter without nBins draws points as before", {
    expect_equal(tail(names(formals(eda_plot_scatter)), 1), "nBins")
    p <- eda_plot_scatter(mtcars, "wt", "mpg")
    expect_equal(layer_classes(p), c("GeomPoint", "GeomSmooth"))
    expect_null(p$scales$get_scales("fill"))
    expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]), nrow(mtcars))
})

test_that("nBins counts every row and keeps the fitted line", {
    scatter <- function(...) eda_plot_scatter(ggplot2::diamonds, "carat", "price", xLog = TRUE, yLog = TRUE, ...)
    p <- scatter(nBins = 60)
    expect_equal(layer_classes(p), c("GeomBin2d", "GeomSmooth"))
    expect_equal(drawn_rows(p), 53940)
    expect_equal(ggplot2::ggplot_build(p)$data[[2]], ggplot2::ggplot_build(scatter())$data[[2]])
    expect_equal(p$labels$title, scatter()$labels$title)
})

test_that("counts are colored on a log scale from light to dark", {
    p <- eda_plot_scatter(ggplot2::diamonds, "carat", "price", nBins = 60)
    b <- ggplot2::ggplot_build(p)
    sc <- b$plot$scales$get_scales("fill")
    expect_equal(sc$get_transformation()$name, "log-10")
    expect_equal(sc$name, "rows")
    expect_equal(sc$labels(12345), "12,345")
    d <- b$data[[1]]
    expect_equal(unique(d$fill[d$count == min(d$count)]), "#CDEFF9")
    expect_equal(unique(d$fill[d$count == max(d$count)]), "#00303D")
})

test_that("each panel counts all rows", {
    p <- eda_plot_scatter(ggplot2::diamonds, c("carat", "depth"), "price", nBins = 60)
    expect_s3_class(p$facet, "FacetWrap")
    expect_equal(drawn_rows(p), c(53940, 53940))
})

test_that("no rows within the axis limits are lost at the edges", {
    d <- ggplot2::diamonds
    inside <- function(v, limits) {
        (is.na(limits[1]) | v >= limits[1]) & (is.na(limits[2]) | v <= limits[2])
    }
    lLimits <- list(list(c(0.5, 2), c(500, 10000)),
                    list(c(0.7, 1.01), c(1000, 5000)),
                    list(c(NA, 2), c(NA, 9000)),
                    list(c(0.1, 10), c(100, 30000)))
    for(l in lLimits) {
        for(nBins in c(7, 60)) {
            p <- eda_plot_scatter(d, "carat", "price", xLog = TRUE, yLog = TRUE,
                                  xLimits = l[[1]], yLimits = l[[2]], nBins = nBins)
            expect_equal(drawn_rows(p), sum(inside(d$carat, l[[1]]) & inside(d$price, l[[2]])))
        }
    }
    p <- eda_plot_scatter(d, c("carat", "depth"), "price", yLimits = c(500, 10000), nBins = 60)
    expect_equal(drawn_rows(p), rep(sum(inside(d$price, c(500, 10000))), 2))

    # the fitted line uses the same rows as without nBins
    scatter <- function(...) {
        p <- eda_plot_scatter(d, "carat", "price", xLog = TRUE, yLog = TRUE,
                              xLimits = c(0.5, 2), yLimits = c(500, 10000), ...)
        suppressWarnings(ggplot2::ggplot_build(p))$data[[2]]
    }
    expect_equal(scatter(nBins = 60), scatter())
})

test_that("nBins works with nLabel and without a fitted line", {
    cars <- tibble::rownames_to_column(mtcars, "car")
    scatter <- function(...) eda_plot_scatter(cars, c("hp", "wt"), "mpg", nLabel = 2, feature_id = "car", ...)
    p <- scatter(nBins = 10)
    expect_equal(layer_classes(p), c("GeomBin2d", "GeomSmooth", "GeomPoint", "GeomLabelRepel"))
    expect_equal(drawn_rows(p), c(32, 32))
    expect_equal(p$layers[[4]]$data, scatter()$layers[[4]]$data)
    expect_buildable(p)

    expect_equal(layer_classes(eda_plot_scatter(mtcars, "wt", "mpg", add_lm = FALSE, nBins = 10)), "GeomBin2d")
})

test_that("xLimits and xLabelsScale apply without xLog", {
    p <- eda_plot_scatter(mtcars, "wt", "mpg", xLimits = c(2, 4), xLabelsScale = scales::label_number(suffix = "t"))
    b <- suppressWarnings(ggplot2::ggplot_build(p))
    expect_equal(b$layout$panel_scales_x[[1]]$get_limits(), c(2, 4))
    expect_equal(p$scales$get_scales("x")$labels(2), "2t")
    expect_equal(p$labels$x, "wt")
    inside <- mtcars$wt >= 2 & mtcars$wt <= 4
    expect_equal(sum(!is.na(b$data[[1]]$x)), sum(inside))

    # the line is fitted to the rows within the limits, as it is with xLog
    fit <- lm(mpg ~ wt, data = mtcars[inside, ])
    expect_equal(b$data[[2]]$y, unname(predict(fit, data.frame(wt = b$data[[2]]$x))))

    # only a given limit or label adds a scale
    expect_null(eda_plot_scatter(mtcars, "wt", "mpg")$scales$get_scales("x"))
    # panels of several features keep their own ranges
    p <- eda_plot_scatter(mtcars, c("wt", "hp"), "mpg", xLimits = c(2, 4))
    expect_null(p$scales$get_scales("x"))
    expect_buildable(p)
})

test_that("xLimits without xLog loses no rows with nBins", {
    d <- ggplot2::diamonds
    for(nBins in c(7, 60)) {
        p <- eda_plot_scatter(d, "carat", "price", xLimits = c(0.7, 1.01), yLimits = c(1000, 5000), nBins = nBins)
        expect_equal(drawn_rows(p), sum(d$carat >= 0.7 & d$carat <= 1.01 & d$price >= 1000 & d$price <= 5000))
    }
})
