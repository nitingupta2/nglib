#' Histograms of numerical features
#'
#' UNIVARIATE (numerical): histograms, or density curves, of one or more
#' numerical features. Multiple features are drawn as facets with free scales.
#'
#' @param dfInput A data frame.
#' @param vFeaturesNum Character vector of numerical column names.
#' @param nBins Number of histogram bins.
#' @param nCols Number of facet columns; `NULL` lets ggplot2 decide.
#' @param xLog If `TRUE`, use a log10 x axis.
#' @param xLabelsScale Labels for the x axis, e.g. [scales::label_comma()].
#' @param eda_plot_density If `TRUE`, draw density curves instead of
#'   histograms.
#' @param plotTitle Plot title, used when more than one feature is plotted.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_histograms(mtcars, c("mpg", "wt", "disp", "hp"))
#' eda_plot_histograms(ggplot2::diamonds, "price", xLog = TRUE,
#'                     xLabelsScale = scales::label_dollar())
eda_plot_histograms <- function(dfInput, vFeaturesNum, nBins = 30, nCols = NULL,
                                xLog = FALSE, xLabelsScale = waiver(),
                                eda_plot_density = FALSE,
                                plotTitle = "Distributions of numerical features") {

    df <- dfInput %>%
        select(all_of(vFeaturesNum)) %>%
        pivot_longer(everything(), names_to = "feature", values_to = "value") %>%
        group_by(feature) %>%
        drop_na()

    plotTitle <- ifelse(length(vFeaturesNum) == 1,
                        ifelse(xLog, glue::glue("Distribution of {vFeaturesNum} (log scale)"), glue::glue("Distribution of {vFeaturesNum}")),
                        plotTitle)

    if(eda_plot_density) {
        p <- ggplot(data = df, aes(x = value)) +
            geom_density(color = "#F37735") +
            labs(title = plotTitle, x = "")
    } else {
        p <- ggplot(data = df, aes(x = value)) +
            geom_histogram(bins = nBins, color = "white", fill = "#F37735") +
            labs(title = plotTitle, x = "")
    }

    if(length(vFeaturesNum) > 1) {
        p <- p + facet_wrap(~feature, scales = "free", ncol = nCols)
    } else {
        p <- p + labs(x = vFeaturesNum)
    }

    if(xLog) {
        p <- p + scale_x_log10(labels = xLabelsScale)
    }

    return(p)
}

#' Column plot of a categorical feature
#'
#' UNIVARIATE (categorical): counts of each category, ordered by count unless
#' the feature is an ordered factor.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_cat Name of a categorical column.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_column(ggplot2::mpg, "class")
eda_plot_column <- function(dfInput, feature_cat) {

    df <- data.frame(x = dfInput[[feature_cat]]) %>%
        count(x) %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(as.factor(x), n)})

    p <- ggplot(df, aes(x = x, y = n, fill = x)) +
        geom_col(color = "white") +
        scale_fill_quant(palette = "metro", guide = "none") +
        coord_flip() +
        labs(title = feature_cat, x = "", y = "") +
        theme(plot.title = element_text(size = 14))

    return(p)
}


#' Counts of missing values by feature
#'
#' UNIVARIATE (missing values): column plot of the number of `NA`s in each
#' feature that has any, colored by the feature's class.
#'
#' @inheritParams eda_plot_histograms
#'
#' @return A ggplot object, or invisibly `NULL` with a message if `dfInput`
#'   has no missing values.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_missing_counts(airquality)
eda_plot_missing_counts <- function(dfInput) {
    vColClass <- map_chr(dfInput, function(Z) class(Z)[1])

    dfMissing <- tibble::tibble(feature = names(dfInput),
                                n = nrow(dfInput),
                                na_count = unname(colSums(is.na(dfInput)))) %>%
        mutate(perc_na = na_count*100/n,
               feature_class = vColClass[feature]) %>%
        dplyr::filter(na_count > 0) %>%
        arrange(desc(na_count)) %>%
        mutate(feature = fct_reorder(feature, na_count))

    if(nrow(dfMissing) > 0) {
        p <- ggplot(dfMissing, aes(x = feature, y = na_count)) +
            geom_col(aes(fill = feature_class)) +
            geom_label(aes(label = na_count), hjust = -0.1, size = 2.8) +
            expand_limits(y = c(0, 1.2*max(dfMissing$na_count))) +
            scale_fill_quant(palette = "metro", name = "Type") +
            coord_flip() +
            labs(title = "Missing values",
                 x = "",
                 y = "count of NAs")

        return(p)
    } else {
        message("No missing values in dataset")
        invisible(NULL)
    }
}


#' Map of missing values and column types
#'
#' UNIVARIATE (missing values): a [visdat::vis_dat()] map of every cell,
#' colored by column class with missing values highlighted, styled with
#' [theme_quant()] in the font of the current session theme.
#'
#' @inheritParams eda_plot_histograms
#' @param plotTitle Plot title. Defaults to `"Missing values"`.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_missing_values(airquality)
eda_plot_missing_values <- function(dfInput, plotTitle = NULL) {
    if(is.null(plotTitle)) plotTitle <- "Missing values"

    p <- visdat::vis_dat(dfInput) +
        theme_quant(font_family = .session_font_family()) +
        theme(panel.border = element_rect(color = "white")) +
        theme(axis.text.x = element_text(angle = 45, hjust = 0)) +
        labs(title = plotTitle)
    return(p)
}


#' Normal Q-Q plot
#'
#' UNIVARIATE (numerical): normal quantile-quantile plot of a sample, e.g.
#' model residuals.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_sample Name of a numerical column.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' df <- data.frame(resid = residuals(lm(mpg ~ wt, data = mtcars)))
#' eda_plot_normal_qq(df, "resid")
eda_plot_normal_qq <- function(dfInput, feature_sample) {

    df <- data.frame(x = dfInput[[feature_sample]])

    p <- ggplot(df, aes(sample = x)) +
        stat_qq() +
        stat_qq_line() +
        labs(title = "Normal Q-Q", x = "Theoretical Quantiles", y = "Standardized Residuals") +
        theme(plot.title = element_text(size = 14))

    return(p)
}


#' Scatter plots of numerical features against a target
#'
#' BIVARIATE (numerical-numerical): scatter plots of `feature_y` against each
#' of `vFeaturesNum`, faceted when there is more than one, with an optional
#' linear fit. Optionally, the points that most influence a linear fit, such
#' as a few very large houses sold at a low price, are highlighted and
#' labelled. For large data sets, whose points merge into a solid block, set
#' `nBins` to draw the number of rows in each small square instead.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_y Name of the numerical column for the y axis.
#' @param alpha Point transparency.
#' @param add_lm If `TRUE`, add a linear regression line.
#' @param xLimits Limits of the x axis, or `NULL`.
#' @param yLimits Limits of the y axis, or `NULL`.
#' @param yLog If `TRUE`, use a log10 y axis.
#' @param yLabelsScale Labels for the y axis.
#' @param nLabel Maximum number of influential points to label in each panel;
#'   `0` labels none.
#' @param feature_id Optional name of a column used to label points. If
#'   `NULL`, points are labelled with their row number.
#' @param labelBy How influential points are picked: `"leverage"`, the hat
#'   value of a point in the linear fit of `feature_y` on the feature, which
#'   is high when its x is far from the rest; or `"cooks"`, Cook's distance,
#'   which is high only when such a point also has a large residual, i.e. it
#'   pulls the fit.
#' @param nBins If not `NULL`, the number of bins along each axis: the rows in
#'   each bin are counted and colored from light to dark on a log10 scale
#'   instead of drawing points. `60` works well for tens of thousands of rows.
#'   `alpha` has no effect on the bins.
#'
#' @details `xLog`, `xLimits` and `xLabelsScale` only apply when a single
#' feature is plotted. Rows outside the axis limits are dropped before the
#' linear fit.
#'
#' Influence is computed from `lm(y ~ x)` in each panel, on log10 scales
#' where the axes are logged. Only points beyond the usual cutoff of `4 / n`
#' (twice the mean leverage for a simple regression, or the usual Cook's
#' distance cutoff) are labelled, at most `nLabel` per panel, the most
#' influential first.
#'
#' The linear fit and the influence are always computed from the rows, not
#' from the bins of `nBins`.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_scatter(mtcars, c("wt", "disp", "hp"), feature_y = "mpg")
#' eda_plot_scatter(ggplot2::diamonds, "carat", "price", alpha = 0.05,
#'                  xLog = TRUE, yLog = TRUE)
#' eda_plot_scatter(ggplot2::diamonds, "carat", "price", xLog = TRUE, yLog = TRUE,
#'                  nBins = 60)
#'
#' df <- tibble::rownames_to_column(mtcars, "car")
#' eda_plot_scatter(df, "hp", "mpg", nLabel = 3, feature_id = "car")
#' eda_plot_scatter(df, c("hp", "wt"), "mpg", nLabel = 2, feature_id = "car",
#'                  labelBy = "cooks")
eda_plot_scatter <- function(dfInput, vFeaturesNum, feature_y, alpha = 0.3, add_lm = TRUE,
                             xLog = FALSE, xLimits = NULL, xLabelsScale = waiver(),
                             yLog = FALSE, yLimits = NULL, yLabelsScale = waiver(),
                             nLabel = 0, feature_id = NULL, labelBy = c("leverage", "cooks"),
                             nBins = NULL) {
    labelBy <- match.arg(labelBy)

    vFeaturesUnique <- unique(c(vFeaturesNum, feature_y))

    vId <- if(is.null(feature_id)) {seq_len(nrow(dfInput))} else {dfInput[[feature_id]]}

    df <- dfInput %>%
        select(all_of(vFeaturesUnique)) %>%
        mutate(.id = vId) %>%
        pivot_longer(-all_of(c(feature_y, ".id")), names_to = "feature", values_to = "x") %>%
        select(all_of(feature_y), "feature", "x", ".id") %>%
        set_names(c("y", "feature", "x", "id"))

    p <- ggplot(df, aes(x = x, y = y))

    if(is.null(nBins)) {
        oob <- scales::oob_censor
        p <- p + geom_point(color = "#00AEDB", alpha = alpha)
    } else {
        # ggplot2 drops bins that stick out of the axis limits, so line them up
        # with the limits, and allow for rounding errors at the edges
        oob <- .oob_censor_outside
        binBoundary <- list(x = if(length(vFeaturesNum) == 1) {.bin_boundary(xLimits, xLog)} else {0},
                            y = .bin_boundary(yLimits, yLog))
        p <- p +
            geom_bin_2d(bins = nBins, boundary = binBoundary) +
            scale_fill_gradient(low = "#CDEFF9", high = "#00303D", transform = "log10",
                                name = "rows", labels = label_comma())
    }

    p <- p + labs(x = "")

    if(add_lm) {
        p <- p + geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#D11141")
    }

    if(xLog & length(vFeaturesNum) == 1) {
        p <- p +
            scale_x_log10(name = glue::glue("{vFeaturesNum} (log scale)"), limits = xLimits, labels = xLabelsScale, oob = oob)
    } else if(length(vFeaturesNum) == 1 && !(is.null(xLimits) && inherits(xLabelsScale, "waiver"))) {
        p <- p +
            scale_x_continuous(limits = xLimits, labels = xLabelsScale, oob = oob)
    }

    if(yLog) {
        p <- p +
            scale_y_log10(name = glue::glue("{feature_y} (log scale)"), limits = yLimits, labels = yLabelsScale, oob = oob) +
            labs(title = glue::glue("Scatterplots of {feature_y} w.r.t numerical features"))
    } else {
        p <- p +
            scale_y_continuous(name = feature_y, limits = yLimits, labels = yLabelsScale, oob = oob) +
            labs(title = glue::glue("Scatterplots of {feature_y} w.r.t numerical features"))
    }

    if(length(vFeaturesNum) > 1) {
        p <- p + facet_wrap(~feature, scales = "free_x")
    } else {
        p <- p + labs(x = vFeaturesNum, title = glue::glue("Scatterplot of {feature_y} v/s {vFeaturesNum}"))
    }

    if(nLabel > 0) {
        xLogFit <- xLog & length(vFeaturesNum) == 1
        dfLabel <- df %>%
            dplyr::filter(!is.na(x), !is.na(y), !xLogFit | x > 0, !yLog | y > 0) %>%
            group_by(feature) %>%
            mutate(influence = .influence(if(xLogFit) {log10(x)} else {x},
                                          if(yLog) {log10(y)} else {y},
                                          labelBy)) %>%
            dplyr::filter(influence > 4 / dplyr::n()) %>%
            dplyr::slice_max(influence, n = nLabel, with_ties = FALSE) %>%
            ungroup()

        if(nrow(dfLabel) > 0) {
            p <- p +
                geom_point(data = dfLabel, color = "#D11141") +
                ggrepel::geom_label_repel(data = dfLabel, aes(label = id), size = 2.8,
                                          max.overlaps = Inf, seed = 1)
        }
    }
    return(p)
}

# Where to line up bins on an axis: its first given limit, or 0 if it has none.
.bin_boundary <- function(limits, isLog) {
    limits <- limits[!is.na(limits)]
    if(length(limits) == 0) return(0)
    return(if(isLog) {log10(limits[1])} else {limits[1]})
}

# scales::oob_censor() that keeps values outside the range by a rounding error
.oob_censor_outside <- function(x, range = c(0, 1), ...) {
    scales::oob_censor(x, range + c(-1, 1) * 1e-9 * diff(range))
}

# Leverage (hat values) or Cook's distance of each point in lm(y ~ x).
.influence <- function(x, y, labelBy) {
    if(length(x) < 3) return(rep(0, length(x)))
    fit <- stats::lm(y ~ x)
    vInfluence <- if(labelBy == "leverage") {stats::hatvalues(fit)} else {stats::cooks.distance(fit)}
    vInfluence[is.na(vInfluence)] <- 0
    return(unname(vInfluence))
}


#' Box plots of a numerical feature by category
#'
#' BIVARIATE (categorical-numerical): box plots of `feature_num` for each
#' category of `feature_cat`, ordered by median unless the feature is an
#' ordered factor.
#'
#' @inheritParams eda_plot_scatter
#' @param feature_cat Name of a categorical column.
#' @param feature_num Name of a numerical column.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_box(ggplot2::mpg, "class", "hwy")
eda_plot_box <- function(dfInput, feature_cat, feature_num, yLog = FALSE, yLimits = NULL, yLabelsScale = waiver()) {

    df <- data.frame(x = dfInput[[feature_cat]], y = dfInput[[feature_num]]) %>%
        group_by(x) %>%
        mutate(median_x = median(y, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(as.factor(x), median_x)})

    p <- ggplot(df, aes(x = x, y = y, fill = x)) +
        geom_boxplot() +
        scale_fill_quant(palette = "metro", name = feature_cat, guide = "none") +
        coord_flip(ylim = yLimits) +
        labs(title = feature_cat, x = "")

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_num} (log scale)"), labels = yLabelsScale)
    } else {
        p <- p + scale_y_continuous(name = feature_num, labels = yLabelsScale)
    }
    return(p)
}


#' Bar plot of the median or mean of a numerical feature by category
#'
#' BIVARIATE (categorical-numerical): median or mean of `feature_num` for each
#' category of `feature_cat`, ordered by that value unless the feature is an
#' ordered factor.
#'
#' @inheritParams eda_plot_box
#' @param summaryFun Summary of `feature_num`, `"median"` or `"mean"`. Use
#'   `"mean"` for a yes/no (logical or 0/1) column: its mean is the rate,
#'   which the median hides. See also [eda_plot_rate()].
#'
#' @return A ggplot object. Its data has the median or mean of each category
#'   in the column `median_x`.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_bar(ggplot2::mpg, "class", "hwy")
#'
#' # share of cars with a manual transmission
#' eda_plot_bar(mtcars, "cyl", "am", summaryFun = "mean")
eda_plot_bar <- function(dfInput, feature_cat, feature_num, yLabelsScale = waiver(),
                         summaryFun = c("median", "mean")) {
    summaryFun <- match.arg(summaryFun)
    summarise_num <- if(summaryFun == "mean") mean else median
    vNum <- .yes_no_to_number(dfInput[[feature_num]], feature_num, summaryFun)

    df <- data.frame(x = dfInput[[feature_cat]], y = vNum) %>%
        group_by(x) %>%
        summarise(median_x = summarise_num(y, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(as.factor(x), median_x)})

    p <- ggplot(df, aes(x = x, y = median_x, fill = x)) +
        geom_col() +
        scale_fill_quant(palette = "metro", name = feature_cat, guide = "none") +
        scale_y_continuous(labels = yLabelsScale) +
        coord_flip() +
        labs(title = feature_cat, x = "", y = glue::glue("{stringr::str_to_title(summaryFun)} {feature_num}"))
    return(p)
}


# A logical column as 0/1, any other column unchanged. Says so if the median of
# a yes/no (logical or 0/1) column is about to be used.
.yes_no_to_number <- function(x, feature_num, summaryFun) {
    isYesNo <- is.logical(x) || (is.numeric(x) && !all(is.na(x)) && all(x[!is.na(x)] %in% c(0, 1)))
    if(isYesNo && summaryFun == "median") {
        message(glue::glue("`{feature_num}` is a yes/no column, and its median hides the rate. ",
                           "Use summaryFun = \"mean\" to show the rate."))
    }
    return(if(is.logical(x)) {as.integer(x)} else {x})
}


#' Ridgeline densities of a numerical feature by category
#'
#' BIVARIATE (categorical-numerical): density of `feature_num` for each
#' category of `feature_cat`, drawn as ridgelines with
#' [ggridges::geom_density_ridges()].
#'
#' @inheritParams eda_plot_box
#' @inheritParams eda_plot_scatter
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_density(ggplot2::diamonds, "cut", "price", xLog = TRUE)
eda_plot_density <- function(dfInput, feature_cat, feature_num, alpha = 0.9, xLog = FALSE, xLimits = NULL, xLabelsScale = waiver()) {

    df <- data.frame(x = dfInput[[feature_num]], y = dfInput[[feature_cat]]) %>%
        group_by(y) %>%
        mutate(median_y = median(x, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(y = if(is.ordered(y)) {y} else {fct_reorder(as.factor(y), median_y)})

    p <- ggplot(df) +
        geom_density_ridges(aes(x = x, y = y, fill = y), color = "lightgrey", alpha = alpha, scale = 4) +
        scale_fill_quant(palette = "metro", name = feature_cat, guide = "none") +
        labs(title = feature_cat, x = feature_num, y = "")

    if(xLog) {
        p <- p + scale_x_log10(name = glue::glue("{feature_num} (log scale)"), limits = xLimits, labels = xLabelsScale)
    } else {
        p <- p + scale_x_continuous(name = feature_num, limits = xLimits, labels = xLabelsScale)
    }
    return(p)
}


#' Overlaid densities of numerical features by category
#'
#' MULTIVARIATE (numerical-categorical): one panel per numerical feature with
#' the density curve of each category of `feature_cat` overlaid, to show which
#' features separate the categories. Each curve is scaled to its own category
#' rather than to its number of rows, so a small category stays visible.
#' Density heights aren't comparable between panels, so the y axis has no
#' labels.
#'
#' Panels follow the order of `vFeaturesNum`. Categories keep their level
#' order and have the same color in every panel; two categories use the
#' blue/red `heatmap` palette. Missing feature values are dropped. Rows where
#' `feature_cat` is missing are also dropped, and the caption says how many. A
#' category with fewer than two values of a feature has no curve in that panel.
#'
#' With more than about four categories the curves hide each other; use the
#' ridgelines of [eda_plot_density()] instead, one feature at a time. To rank
#' features by their relationship with a numerical or two-valued target, see
#' [eda_plot_target_correlations()].
#'
#' @inheritParams eda_plot_histograms
#' @param feature_cat Name of the categorical column used for color.
#' @param alpha Opacity of the filled curves, from 0 to 1.
#' @param plotTitle Plot title. If `NULL`, a title naming `feature_cat` is
#'   used.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_density_by_class(iris, c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width"),
#'                           "Species")
#' eda_plot_density_by_class(mtcars, c("wt", "hp", "qsec"), "am", nCols = 3)
eda_plot_density_by_class <- function(dfInput, vFeaturesNum, feature_cat, nCols = NULL,
                                      alpha = 0.4, plotTitle = NULL) {

    vUnknown <- setdiff(c(vFeaturesNum, feature_cat), names(dfInput))
    if(length(vUnknown) > 0) {
        stop(glue::glue("Not in `dfInput`: {paste0('`', vUnknown, '`', collapse = ', ')}"), call. = FALSE)
    }

    vFeaturesNum <- unique(vFeaturesNum)
    isNum <- vapply(vFeaturesNum, function(Z) is.numeric(dfInput[[Z]]), logical(1))
    if(!all(isNum)) {
        stop(glue::glue("Columns in `vFeaturesNum` must be numerical, but these are not: ",
                        "{paste0('`', vFeaturesNum[!isNum], '`', collapse = ', ')}"), call. = FALSE)
    }

    vCategory <- as.factor(dfInput[[feature_cat]])
    nDropped <- sum(is.na(as.character(vCategory)))

    df <- dplyr::bind_rows(lapply(vFeaturesNum, function(Z) {
        tibble::tibble(feature = Z, value = as.numeric(dfInput[[Z]]), category = vCategory)
    })) %>%
        dplyr::filter(!is.na(value), !is.na(as.character(category))) %>%
        mutate(feature = factor(feature, levels = vFeaturesNum),
               category = droplevels(category))

    plotPalette <- "metro"
    if(nlevels(df$category) == 2) {
        plotPalette <- "heatmap"
    }

    if(is.null(plotTitle)) {
        plotTitle <- if(length(vFeaturesNum) == 1) {
            glue::glue("Distribution of {vFeaturesNum} by {feature_cat}")
        } else {
            glue::glue("Distributions of numerical features by {feature_cat}")
        }
    }

    p <- ggplot(df, aes(x = value, color = category, fill = category)) +
        geom_density(alpha = alpha) +
        scale_color_quant(palette = plotPalette, name = feature_cat) +
        scale_fill_quant(palette = plotPalette, name = feature_cat) +
        theme(legend.position = "top",
              axis.text.y = element_blank(),
              axis.ticks.y = element_blank()) +
        labs(title = plotTitle,
             x = "",
             y = "density",
             caption = if(nDropped > 0) {glue::glue("{nDropped} rows with missing {feature_cat} dropped")} else {NULL})

    if(length(vFeaturesNum) > 1) {
        p <- p + facet_wrap(~feature, scales = "free", ncol = nCols)
    } else {
        p <- p + labs(x = vFeaturesNum)
    }

    return(p)
}


#' Stacked proportions of one categorical feature by another
#'
#' BIVARIATE (categorical-categorical): for each category of `feature_cat1`,
#' the proportion of its rows in each category of `feature_cat2`. Missing
#' values of `feature_cat2` are counted and drawn in grey.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_cat1 Name of the categorical column on the axis.
#' @param feature_cat2 Name of the categorical column used for fill.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_stacked_bar(ggplot2::mpg, "class", "drv")
eda_plot_stacked_bar <- function(dfInput, feature_cat1, feature_cat2) {
    df <- data.frame(x = dfInput[[feature_cat1]], y = dfInput[[feature_cat2]]) %>%
        mutate(x = as.factor(x), y = as.factor(y))

    # position = "fill" scales the counts within each bar. after_stat(prop)
    # would instead give shares within each fill category.
    p <- ggplot(df) +
        geom_bar(aes(x = x, fill = y), position = "fill") +
        coord_flip() +
        scale_fill_quant(palette = "metro", name = feature_cat2, discrete = TRUE, na.value = "grey85") +
        labs(title = feature_cat1, x = "", y = "Proportion")

    return(p)
}


#' Scatter plot of two numerical features colored by a category
#'
#' MULTIVARIATE (numerical-numerical-categorical): scatter plot of
#' `feature_y` against `feature_x` with points colored by `feature_cat`.
#' Categories are ordered by their median `feature_y`; a two-level category
#' uses the blue/red `heatmap` palette.
#'
#' @inheritParams eda_plot_scatter
#' @param feature_x Name of the numerical column for the x axis.
#' @param feature_cat Name of the categorical column used for color.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_scatter_cat(ggplot2::mpg, "displ", "hwy", "drv")
eda_plot_scatter_cat <- function(dfInput, feature_x, feature_y, feature_cat, alpha = 0.3,
                                 xLog = FALSE, xLimits = NULL, xLabelsScale = waiver(),
                                 yLog = FALSE, yLimits = NULL, yLabelsScale = waiver()) {

    df <- data.frame(x = dfInput[[feature_x]], y = dfInput[[feature_y]], z = dfInput[[feature_cat]]) %>%
        group_by(z) %>%
        mutate(median_y = median(y, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(z = if(is.ordered(z)) {z} else {fct_reorder(as.factor(z), median_y)})

    plotPalette <- "metro"
    if(length(levels(df$z)) == 2) {
        plotPalette <- "heatmap"
    }

    p <- ggplot(df, aes(x = x, y = y, color = z)) +
        geom_point(alpha = alpha, size = 2) +
        scale_color_quant(name = feature_cat, palette = plotPalette, reverse = TRUE) +
        labs(title = paste("Scatterplot of", feature_y, "v/s", feature_x, "w.r.t.", feature_cat),
             x = feature_x,
             y = feature_y) +
        guides(color = guide_legend(reverse = TRUE))

    if(xLog) {
        p <- p + scale_x_log10(name = glue::glue("{feature_x} (log scale)"), limits = xLimits, labels = xLabelsScale)
    } else {
        p <- p + scale_x_continuous(name = feature_x, limits = xLimits, labels = xLabelsScale)
    }

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_y} (log scale)"), limits = yLimits, labels = yLabelsScale)
    } else {
        p <- p + scale_y_continuous(name = feature_y, limits = yLimits, labels = yLabelsScale)
    }

    return(p)
}


#' Faceted scatter plots of two numerical features by category
#'
#' MULTIVARIATE (numerical-numerical-categorical): one scatter panel per
#' category of `feature_cat`, optionally over a grey background of all
#' points so each category can be compared with the whole.
#'
#' @inheritParams eda_plot_scatter_cat
#' @param overlayAllPoints If `TRUE`, draw all points in light grey behind
#'   each panel.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_scatter_cat_facets(ggplot2::mpg, "displ", "hwy", "drv")
eda_plot_scatter_cat_facets <- function(dfInput, feature_x, feature_y, feature_cat, alpha = 0.3,
                                        xLog = FALSE, xLimits = NULL, xLabelsScale = waiver(),
                                        yLog = FALSE, yLimits = NULL, yLabelsScale = waiver(),
                                        overlayAllPoints = TRUE) {

    df <- data.frame(x = dfInput[[feature_x]], y = dfInput[[feature_y]], z = dfInput[[feature_cat]]) %>%
        group_by(z) %>%
        mutate(median_z = median(y, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(z = if(is.ordered(z)) {z} else {fct_reorder(as.factor(z), median_z)})

    p <- ggplot(df, aes(x = x, y = y, color = z))

    if(overlayAllPoints) {
        df_bg <- data.frame(x = dfInput[[feature_x]], y = dfInput[[feature_y]])
        p <- p + geom_point(data = df_bg, aes(x = x, y = y), color = "lightgrey", inherit.aes = FALSE, show.legend = FALSE)
    }

    p <- p + geom_point(alpha = alpha, size = 2) +
        facet_wrap(~z) +
        scale_color_quant(palette = "metro", name = feature_cat) +
        labs(title = paste("Scatterplot of", feature_y, "v/s", feature_x, "facetted by", feature_cat),
             x = feature_x,
             y = feature_y)

    if(xLog) {
        p <- p + scale_x_log10(name = glue::glue("{feature_x} (log scale)"), limits = xLimits, labels = xLabelsScale)
    } else {
        p <- p + scale_x_continuous(name = feature_x, limits = xLimits, labels = xLabelsScale)
    }

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_y} (log scale)"), limits = yLimits, labels = yLabelsScale)
    } else {
        p <- p + scale_y_continuous(name = feature_y, limits = yLimits, labels = yLabelsScale)
    }

    return(p)
}


#' Heat map of a numerical median or mean across two categorical features
#'
#' MULTIVARIATE (categorical-categorical-numerical): tiles of the median
#' or mean of `feature_num` for each combination of `feature_cat1` and
#' `feature_cat2`. Both axes are ordered by the median or mean unless they are
#' ordered factors.
#'
#' A value based on a few rows can look as meaningful as one of hundreds, so cells
#' with fewer than `minCount` rows are drawn in grey and left out of the color
#' scale, and the caption says how many there are. Each tile can also show its
#' row count. Combinations with no rows are left blank.
#'
#' @inheritParams eda_plot_stacked_bar
#' @param feature_cat1 Name of the categorical column for the x axis.
#' @param feature_cat2 Name of the categorical column for the y axis.
#' @param feature_num Name of the numerical column to summarise.
#' @param minCount Cells with fewer rows than this are greyed out. Use `1` to
#'   color every cell.
#' @param showCounts If `TRUE`, label each tile with its number of rows.
#' @param summaryFun Summary of `feature_num`, `"median"` or `"mean"`. Use
#'   `"mean"` for a yes/no (logical or 0/1) column: its mean is the rate,
#'   which the median hides.
#'
#' @return A ggplot object. Its data has one row per cell with the median or
#'   mean `z` and the row count `n`.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_heatmap(ggplot2::diamonds, "cut", "color", "price")
#' eda_plot_heatmap(ggplot2::mpg, "class", "manufacturer", "hwy", minCount = 5)
#'
#' # survival rate on the Titanic
#' dfTitanic <- tidyr::uncount(as.data.frame(Titanic), Freq)
#' dfTitanic$survived <- as.integer(dfTitanic$Survived == "Yes")
#' eda_plot_heatmap(dfTitanic, "Sex", "Class", "survived", summaryFun = "mean")
eda_plot_heatmap <- function(dfInput, feature_cat1, feature_cat2, feature_num,
                             minCount = 10, showCounts = TRUE,
                             summaryFun = c("median", "mean")) {
    summaryFun <- match.arg(summaryFun)
    summarise_num <- if(summaryFun == "mean") mean else median
    vNum <- .yes_no_to_number(dfInput[[feature_num]], feature_num, summaryFun)

    df <- data.frame(x = dfInput[[feature_cat1]], y = dfInput[[feature_cat2]], z = vNum) %>%
        drop_na(z) %>%
        group_by(x) %>%
        mutate(median_x = summarise_num(z, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(as.factor(x), median_x)}) %>%
        group_by(y) %>%
        mutate(median_y = summarise_num(z, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(y = if(is.ordered(y)) {y} else {fct_reorder(as.factor(y), median_y)}) %>%
        group_by(x, y) %>%
        summarise(z = summarise_num(z, na.rm = TRUE), n = dplyr::n(), .groups = "drop") %>%
        mutate(sparse = n < minCount,
               z_fill = ifelse(sparse, NA, z))

    nSparse <- sum(df$sparse)

    p <- ggplot(df) +
        geom_tile(aes(x = x, y = y, fill = z_fill), color = "white") +
        scale_fill_quant(palette = "heatmap", discrete = FALSE, na.value = "grey85",
                         name = paste(stringr::str_to_title(summaryFun), feature_num)) +
        theme(panel.border = element_blank(),
              panel.grid.major = element_blank(),
              panel.grid.minor = element_blank()) +
        labs(title = glue::glue("Heatmap of {summaryFun} {feature_num} w.r.t. {feature_cat1} and {feature_cat2}"),
             x = feature_cat1,
             y = feature_cat2,
             caption = if(nSparse > 0) {glue::glue("{nSparse} of {nrow(df)} cells have fewer than {minCount} rows (grey)")} else {NULL})

    if(showCounts) {
        p <- p + geom_text(aes(x = x, y = y, label = n), size = 2.5,
                           color = ifelse(df$sparse, "grey40", "white"))
    }
    return(p)
}


#' Correlation matrix of numerical features
#'
#' MULTIVARIATE (numerical): clustered correlation heat map of the numerical
#' columns of `dfInput`, styled with [theme_quant()] in the font of the
#' current session theme. Non-numerical columns are ignored. See
#' [plot_correlations_gg()], and [eda_plot_association_matrix()] to include
#' categorical features.
#'
#' @inheritParams eda_plot_histograms
#' @param outlineVar Optional name of a feature whose row and column are
#'   outlined.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_correlation_matrix(mtcars, outlineVar = "mpg")
eda_plot_correlation_matrix <- function(dfInput, outlineVar = NA, plotTitle = "Correlation of numerical features") {
    p <- plot_correlations_gg(dfInput, outlineVar = outlineVar, plotTitle = plotTitle) +
        theme_quant(font_family = .session_font_family()) +
        theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

    return(p)
}


#' Association matrix of features of any type
#'
#' MULTIVARIATE (all types): clustered heat map of [association_matrix()],
#' which extends [eda_plot_correlation_matrix()] to categorical features:
#' correlation between numerical features, Cramer's V between categorical
#' ones and the correlation ratio between the two kinds. Features are ordered
#' by hierarchical clustering on `1 - |association|`, so redundant features
#' end up next to each other whatever their type. Correlations range from -1
#' (red) to 1 (blue); the other measures from 0 to 1. Undefined associations
#' and the diagonal are grey. The plot is styled with [theme_quant()] in the
#' font of the current session theme.
#'
#' @inheritParams association_matrix
#' @param outlineVar Optional name of a feature whose row and column are
#'   outlined, e.g. the target.
#' @param showValues If `TRUE`, print each association on its tile. `NULL`
#'   prints them when there are at most 25 features.
#' @param plotTitle Plot title.
#'
#' @return A ggplot object. Its data has one row per pair of features, with
#'   the association `AssocVal` and the `measure` used.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_association_matrix(ggplot2::mpg, outlineVar = "hwy")
#' eda_plot_association_matrix(ggplot2::diamonds[1:5000, ], outlineVar = "price")
eda_plot_association_matrix <- function(dfInput, method = c("pearson", "spearman"),
                                        ordinalAsNumeric = FALSE, biasCorrect = TRUE,
                                        outlineVar = NA, showValues = NULL,
                                        plotTitle = "Association of features") {
    method <- match.arg(method)

    mAssoc <- association_matrix(dfInput, method = method, ordinalAsNumeric = ordinalAsNumeric,
                                 biasCorrect = biasCorrect)
    mMeasure <- attr(mAssoc, "measure")

    mDist <- 1 - abs(mAssoc)
    mDist[is.na(mDist)] <- 1
    vFeatures <- rownames(mAssoc)[stats::hclust(as.dist(mDist))$order]
    nFeatures <- length(vFeatures)

    if(is.null(showValues)) showValues <- nFeatures <= 25

    dfAssoc <- expand.grid(Var1 = vFeatures, Var2 = vFeatures, stringsAsFactors = FALSE) %>%
        mutate(AssocVal = ifelse(Var1 == Var2, NA, mAssoc[cbind(Var1, Var2)]),
               measure = mMeasure[cbind(Var1, Var2)],
               Var1 = factor(Var1, levels = vFeatures),
               Var2 = factor(Var2, levels = rev(vFeatures)))

    vMeasures <- unique(dfAssoc$measure[!is.na(dfAssoc$AssocVal)])
    vSubtitle <- c(pearson = "Numerical: Pearson r",
                   spearman = "Numerical: Spearman rho",
                   cramers_v = "Categorical: Cram\u00e9r's V",
                   eta = "Mixed: correlation ratio")
    plotSubtitle <- paste(vSubtitle[intersect(names(vSubtitle), vMeasures)], collapse = "; ")
    if(biasCorrect && any(c("cramers_v", "eta") %in% vMeasures)) {
        plotSubtitle <- paste0(plotSubtitle, "\n(V and correlation ratio bias-corrected)")
    }

    p <- ggplot(dfAssoc, aes(x = Var1, y = Var2, fill = AssocVal)) +
        geom_tile(color = "white") +
        scale_fill_gradient2(name = NULL, low = "#D11141", mid = "#F8F5F5", high = "#00AEDB",
                             midpoint = 0, limits = c(-1, 1), na.value = "grey90") +
        coord_fixed() +
        labs(title = plotTitle, subtitle = plotSubtitle, x = "", y = "") +
        theme_quant(font_family = .session_font_family()) +
        theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
              panel.border = element_blank(),
              panel.grid.major = element_blank(),
              panel.grid.minor = element_blank())

    if(showValues) {
        p <- p + geom_text(aes(label = ifelse(is.na(AssocVal), "", sprintf("%.2f", AssocVal))),
                           color = "black", size = 2.5)
    }

    if(!is.na(outlineVar) && outlineVar %in% vFeatures) {
        xOutline <- match(outlineVar, vFeatures)
        yOutline <- match(outlineVar, rev(vFeatures))
        p <- p +
            annotate("rect", xmin = xOutline - 0.5, xmax = xOutline + 0.5, ymin = 0.5, ymax = nFeatures + 0.5,
                     fill = NA, color = "black", linewidth = 0.75) +
            annotate("rect", xmin = 0.5, xmax = nFeatures + 0.5, ymin = yOutline - 0.5, ymax = yOutline + 0.5,
                     fill = NA, color = "black", linewidth = 0.75)
    }

    return(p)
}


#' Correlations of numerical features with a target
#'
#' MULTIVARIATE (numerical): horizontal bars of the correlation of every
#' other numerical column with `feature_y`, sorted by value and labelled.
#' Negative correlations are red and positive ones blue, as in the `heatmap`
#' palette. Use this when a full correlation matrix has too many features to
#' read. Correlations use pairwise-complete observations; features whose
#' correlation is undefined (e.g. constant columns) are dropped.
#'
#' A target with two categories is converted to 1 where it equals `event` and
#' 0 otherwise, so a positive correlation means that the event is more common
#' at high values of the feature.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_y Name of the target: a numerical column, or a factor,
#'   character or logical column with exactly two distinct non-missing values.
#' @param method Correlation method, `"pearson"` or `"spearman"`.
#' @param minAbsCor Only show features whose absolute correlation is at
#'   least this.
#' @param nTop If not `NULL`, only show the `nTop` features with the largest
#'   absolute correlation.
#' @param plotTitle Plot title. If `NULL`, a title naming the method,
#'   `feature_y` and the event is used.
#' @param event The value of a two-valued `feature_y` to convert to 1. If
#'   `NULL`, the default of [eda_plot_rate()] is used for a target that isn't
#'   numerical: the last level of a factor, or the larger value otherwise.
#'
#' @return A ggplot object, or invisibly `NULL` with a message if no feature
#'   is left to plot.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_target_correlations(mtcars, "mpg")
#' eda_plot_target_correlations(ggplot2::diamonds, "price", method = "spearman")
#' eda_plot_target_correlations(transform(iris, large = Sepal.Length > 6), "large")
eda_plot_target_correlations <- function(dfInput, feature_y, method = c("pearson", "spearman"),
                                         minAbsCor = 0, nTop = NULL, plotTitle = NULL,
                                         event = NULL) {
    method <- match.arg(method)

    vTarget <- dfInput[[feature_y]]
    targetLabel <- feature_y

    if(!is.numeric(vTarget) && dplyr::n_distinct(as.character(vTarget), na.rm = TRUE) != 2) {
        stop(glue::glue("`{feature_y}` must be a numerical column or have exactly two distinct non-missing values"),
             call. = FALSE)
    }
    if(!is.numeric(vTarget) || !is.null(event)) {
        lTarget <- .binary_target(dfInput, feature_y, event)
        vTarget <- as.numeric(lTarget$is_event)
        targetLabel <- glue::glue("{feature_y} = {lTarget$event}")
    }

    dfNum <- as.data.frame(dfInput)[vapply(dfInput, is.numeric, logical(1))]
    vFeatures <- setdiff(names(dfNum), feature_y)

    if(length(vFeatures) == 0) {
        stop("`dfInput` has no other numerical columns", call. = FALSE)
    }

    vCor <- cor(dfNum[vFeatures], vTarget, use = "pairwise.complete.obs", method = method)[, 1]

    df <- tibble::tibble(feature = vFeatures, correlation = unname(vCor)) %>%
        dplyr::filter(!is.na(correlation), abs(correlation) >= minAbsCor) %>%
        arrange(desc(abs(correlation)))

    if(!is.null(nTop)) {
        df <- dplyr::slice_head(df, n = nTop)
    }

    if(nrow(df) == 0) {
        message(glue::glue("No features with an absolute correlation of at least {minAbsCor}"))
        return(invisible(NULL))
    }

    df <- df %>%
        mutate(sign = factor(ifelse(correlation < 0, "negative", "positive"), levels = c("positive", "negative")),
               feature = fct_reorder(feature, correlation))

    if(is.null(plotTitle)) {
        plotTitle <- glue::glue("{stringr::str_to_title(method)} correlation with {targetLabel}")
    }

    p <- ggplot(df, aes(x = feature, y = correlation, fill = sign)) +
        geom_col() +
        geom_hline(yintercept = 0, color = "darkgrey") +
        geom_text(aes(label = sprintf("%.2f", correlation), hjust = ifelse(correlation < 0, 1.15, -0.15)), size = 3) +
        scale_fill_quant(palette = "heatmap", drop = FALSE, guide = "none") +
        scale_y_continuous(expand = expansion(mult = 0.15)) +
        coord_flip() +
        labs(title = plotTitle, x = "", y = "correlation")

    return(p)
}


#' Box plots by category within quantile bins of a confounder
#'
#' MULTIVARIATE (categorical-numerical-numerical): box plots of `feature_y`
#' for each category of `feature_cat`, faceted by quantile bins of the
#' numerical `feature_bin`. Holding `feature_bin` roughly constant shows the
#' effect of the category that a plain box plot can hide: e.g. diamonds of a
#' better clarity look cheaper overall only because they tend to be smaller.
#' Categories are ordered by median `feature_y` unless they are an ordered
#' factor. Each facet is labelled with the range of `feature_bin` in it.
#'
#' @inheritParams eda_plot_box
#' @param feature_y Name of the numerical column to compare across
#'   categories.
#' @param feature_bin Name of the numerical column to bin.
#' @param nBins Number of quantile bins. Fewer bins are used when quantiles
#'   are tied.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_box_by_bins(ggplot2::diamonds, "clarity", "price", "carat", yLog = TRUE)
#' eda_plot_box_by_bins(ggplot2::mpg, "drv", "hwy", "displ", nBins = 3)
eda_plot_box_by_bins <- function(dfInput, feature_cat, feature_y, feature_bin, nBins = 4,
                                 yLog = FALSE, yLabelsScale = waiver()) {

    if(!is.numeric(dfInput[[feature_bin]])) {
        stop(glue::glue("`{feature_bin}` must be a numerical column"), call. = FALSE)
    }

    df <- data.frame(x = dfInput[[feature_cat]], y = dfInput[[feature_y]], z = dfInput[[feature_bin]]) %>%
        drop_na(y, z)

    df$bin <- .quantile_bins(df$z, nBins)
    levels(df$bin) <- paste0(feature_bin, ": ", levels(df$bin))

    df <- df %>%
        group_by(x) %>%
        mutate(median_x = median(y, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(as.factor(x), median_x)})

    p <- ggplot(df, aes(x = x, y = y, fill = x)) +
        geom_boxplot() +
        facet_wrap(~bin) +
        scale_fill_quant(palette = "metro", name = feature_cat, guide = "none") +
        coord_flip() +
        labs(title = glue::glue("{feature_y} by {feature_cat} within quantile bins of {feature_bin}"), x = "")

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_y} (log scale)"), labels = yLabelsScale)
    } else {
        p <- p + scale_y_continuous(name = feature_y, labels = yLabelsScale)
    }
    return(p)
}


#' Rate of a yes/no target by group
#'
#' BIVARIATE (categorical or numerical-binary): horizontal bars of the share
#' of rows where the two-valued `feature_y` equals `event`, for each group of
#' `feature_x`. Each bar has a 95% Wilson confidence interval, a dashed line
#' marks the overall rate, and the axis labels give the number of rows in each
#' group, e.g. `"1st (325)"`.
#'
#' A numerical `feature_x` with more than `nBins` distinct values is cut into
#' quantile bins labelled with their ranges, as in [eda_plot_box_by_bins()];
#' otherwise each value is a category. Categories are ordered by rate, while
#' ordered factors and bins keep their own order. Missing values of
#' `feature_x` get a bar of their own called `"(missing)"`, always at the
#' bottom. Rows where `feature_y` is missing are dropped, and the caption says
#' how many.
#'
#' The rate of a few rows can look as meaningful as one of hundreds, so groups
#' with fewer than `minCount` rows are drawn in grey and the caption says how
#' many there are. They still count towards the overall rate.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_x Name of the column to group by, categorical or numerical.
#' @param feature_y Name of the yes/no target: a factor, character, logical or
#'   0/1 column with exactly two distinct non-missing values.
#' @param event The value of `feature_y` whose share is plotted. If `NULL`,
#'   the last level of a factor, or the larger value otherwise: `"yes"` over
#'   `"no"`, `TRUE` or `1`. Check this default for factors, because some data
#'   lists the event first: `modeldata::ad_data$Class` has the levels
#'   `"Impaired"` and `"Control"`, so it needs `event = "Impaired"`.
#' @param nBins Number of quantile bins for a numerical `feature_x`. Fewer
#'   bins are used when quantiles are tied.
#' @param minCount Groups with fewer rows than this are greyed out. Use `1` to
#'   color every bar.
#'
#' @return A ggplot object. Its data has one row per group `x` with the row
#'   count `n`, the number of events `n_event`, the `rate` and its interval
#'   from `lower` to `upper`.
#' @family EDA plots
#' @export
#'
#' @examples
#' dfTitanic <- tidyr::uncount(as.data.frame(Titanic), Freq)
#' eda_plot_rate(dfTitanic, "Class", "Survived")
#'
#' # share of cars with a manual transmission, by quantile bins of weight
#' eda_plot_rate(mtcars, "wt", "am", nBins = 3)
eda_plot_rate <- function(dfInput, feature_x, feature_y, event = NULL, nBins = 5, minCount = 10) {

    if(!feature_x %in% names(dfInput)) {
        stop(glue::glue("`{feature_x}` is not a column of `dfInput`"), call. = FALSE)
    }

    lTarget <- .binary_target(dfInput, feature_y, event)
    event <- lTarget$event

    df <- data.frame(x = dfInput[[feature_x]], is_event = lTarget$is_event)
    nDropped <- sum(is.na(df$is_event))
    df <- drop_na(df, is_event)

    isBinned <- is.numeric(df$x) && dplyr::n_distinct(df$x, na.rm = TRUE) > nBins
    keepOrder <- isBinned || is.ordered(df$x)
    if(isBinned) {
        df$x <- .quantile_bins(df$x, nBins)
    }

    # levels from bottom to top, with missing values first
    df$x <- as.factor(df$x)
    vLevels <- levels(df$x)[!is.na(levels(df$x))]
    if(!keepOrder) {
        vLevels <- names(sort(tapply(df$is_event, factor(df$x, levels = vLevels), mean)))
    }
    vGroups <- as.character(df$x)
    if(anyNA(vGroups)) {
        vGroups[is.na(vGroups)] <- "(missing)"
        vLevels <- union("(missing)", vLevels)
    }

    overall <- mean(df$is_event)

    df <- df %>%
        mutate(x = factor(vGroups, levels = vLevels)) %>%
        group_by(x) %>%
        summarise(n = dplyr::n(), n_event = sum(is_event), .groups = "drop") %>%
        mutate(rate = n_event / n,
               lower = .wilson_interval(n_event, n)$lower,
               upper = .wilson_interval(n_event, n)$upper,
               sparse = n < minCount)

    nSparse <- sum(df$sparse)
    vCaption <- character(0)
    if(nSparse > 0) {
        vCaption <- c(vCaption, glue::glue("{nSparse} of {nrow(df)} groups have fewer than {minCount} rows (grey)"))
    }
    if(nDropped > 0) {
        vCaption <- c(vCaption, glue::glue("{nDropped} rows with missing {feature_y} dropped"))
    }

    vLabels <- paste0(df$x, " (", prettyNum(df$n, big.mark = ","), ")")

    p <- ggplot(df, aes(x = x, y = rate)) +
        geom_col(aes(fill = sparse)) +
        geom_hline(yintercept = overall, linetype = "dashed") +
        geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2, color = "grey30") +
        scale_fill_manual(values = c("FALSE" = "#00AEDB", "TRUE" = "grey85"), guide = "none") +
        scale_x_discrete(labels = set_names(vLabels, as.character(df$x))) +
        scale_y_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.05))) +
        coord_flip() +
        labs(title = glue::glue("{feature_y} by {feature_x}"),
             subtitle = glue::glue("Dashed line: overall share of {sprintf('%.1f', 100 * overall)}%. Intervals: 95% Wilson"),
             x = feature_x,
             y = glue::glue("Share with {feature_y} = {event}"),
             caption = if(length(vCaption) > 0) paste(vCaption, collapse = "; ") else NULL)

    return(p)
}


#' Trend of a target over time or along a number
#'
#' BIVARIATE (date or numerical-numerical or binary): a line of the median or
#' mean of `feature_y`, or of the share of rows where it equals `event`,
#' against `feature_x`. Points are sized by their number of rows, so a spike
#' based on a few rows is easy to spot.
#'
#' A numerical `feature_y` is summarised with `summaryFun` unless `event` is
#' given. A 0/1 column is numerical too, so give `event = 1` to plot its
#' share. Any other `feature_y` must have two categories, and its share is
#' plotted on a percent axis that starts at 0.
#'
#' A Date `feature_x` is grouped by `dateUnit`, with each point at the start
#' of its period; weeks start on Monday. Periods with no rows break the line.
#' A numerical `feature_x` gets one point per value if it has at most `nBins`
#' distinct values. Otherwise it is cut into bins with about the same number
#' of rows, each drawn at the median `feature_x` of its rows.
#'
#' Rows where `feature_x` or `feature_y` is missing are dropped first, so they
#' aren't in the row counts.
#'
#' With `feature_cat`, each category gets its own line and color, using the
#' same periods or bins, so lines can be compared at each point. Categories
#' are ordered by their number of rows unless `feature_cat` is an ordered
#' factor. Categories with less than `minShare` of the rows are grouped into a
#' grey `"Other"` line, and missing values of `feature_cat` get a light grey
#' `"(missing)"` line. More than about five lines are hard to tell apart; raise
#' `minShare` to group more categories.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_x Name of the Date or numerical column for the x axis.
#'   Convert a date-time to Date first.
#' @param feature_y Name of the target: a numerical column, or a factor,
#'   character or logical column with exactly two distinct non-missing values.
#' @param event The value of a two-valued `feature_y` whose share is plotted.
#'   If `NULL` and `feature_y` is not numerical, the default of
#'   [eda_plot_rate()] is used.
#' @param summaryFun Summary of a numerical `feature_y`, `"median"` or
#'   `"mean"`. Not used for shares.
#' @param dateUnit Period to group a Date `feature_x` by: `"month"`, `"day"`,
#'   `"week"`, `"quarter"` or `"year"`.
#' @param nBins Largest number of points for a numerical `feature_x`. Fewer
#'   bins are used when quantiles are tied.
#' @param yLabelsScale Labels for the y axis, e.g. [scales::label_dollar()].
#'   Shares are labelled as percentages by default.
#' @param feature_cat Optional name of a categorical column, to draw one line
#'   per category.
#' @param minShare Categories of `feature_cat` with less than this share of
#'   the rows are grouped into `"Other"`, if there are at least two of them.
#'   Use `0` to keep every category.
#'
#' @return A ggplot object. Its data has one row per point or empty period
#'   (per category with `feature_cat`, in the column `category`) with its
#'   position `x`, the number of rows `n` and the summary `y`, which is `NA`
#'   for an empty period.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_trend(ggplot2::txhousing, "year", "median", yLabelsScale = scales::label_dollar())
#' eda_plot_trend(ggplot2::economics, "date", "uempmed", summaryFun = "mean", dateUnit = "year")
#'
#' # share of cars with a manual transmission, in bins of weight
#' eda_plot_trend(mtcars, "wt", "am", event = 1, nBins = 6)
#'
#' # one line per city
#' dfCities <- subset(ggplot2::txhousing,
#'                    city %in% c("Austin", "Dallas", "Houston", "San Antonio"))
#' eda_plot_trend(dfCities, "year", "median", feature_cat = "city",
#'                yLabelsScale = scales::label_dollar())
eda_plot_trend <- function(dfInput, feature_x, feature_y, event = NULL,
                           summaryFun = c("median", "mean"),
                           dateUnit = c("month", "day", "week", "quarter", "year"),
                           nBins = 30, yLabelsScale = waiver(),
                           feature_cat = NULL, minShare = 0.05) {
    summaryFun <- match.arg(summaryFun)
    dateUnit <- match.arg(dateUnit)

    vUnknown <- setdiff(c(feature_x, feature_y, feature_cat), names(dfInput))
    if(length(vUnknown) > 0) {
        stop(glue::glue("Not in `dfInput`: {paste0('`', vUnknown, '`', collapse = ', ')}"), call. = FALSE)
    }

    x <- dfInput[[feature_x]]
    y <- dfInput[[feature_y]]
    .check_x(x, feature_x)

    isShare <- !is.numeric(y) || !is.null(event)
    if(isShare) {
        lTarget <- .binary_target(dfInput, feature_y, event)
        y <- lTarget$is_event
        yTitle <- glue::glue("Share with {feature_y} = {lTarget$event}")
        if(inherits(yLabelsScale, "waiver")) {
            yLabelsScale <- scales::label_percent()
        }
    } else {
        yTitle <- glue::glue("{stringr::str_to_title(summaryFun)} of {feature_y}")
    }

    hasBoth <- !is.na(x) & !is.na(y)
    if(!any(hasBoth)) {
        stop(glue::glue("No rows have both `{feature_x}` and `{feature_y}`"), call. = FALSE)
    }
    x <- x[hasBoth]
    y <- y[hasBoth]

    lGroups <- .x_groups(x, feature_x, dateUnit, nBins)
    vGroups <- lGroups$group
    vPoints <- lGroups$points
    xTitle <- lGroups$title

    summarise_y <- if(isShare || summaryFun == "mean") mean else median

    if(!is.null(feature_cat)) {
        lCat <- .group_categories(dfInput[[feature_cat]][hasBoth], minShare)
        df <- tibble::tibble(group = vGroups, category = lCat$category, y = y) %>%
            group_by(category, group, .drop = FALSE) %>%
            summarise(n = dplyr::n(),
                      y = if(dplyr::n() > 0) {as.numeric(summarise_y(y))} else {NA_real_},
                      .groups = "drop") %>%
            mutate(x = vPoints[as.integer(group)]) %>%
            select(x, category, n, y)

        p <- ggplot(df, aes(x = x, y = y, color = category))

        # NAs of empty periods break the lines; na.rm drops those at the ends
        # of a line without a warning
        if(nlevels(vGroups) > 1) {
            p <- p + geom_line(na.rm = TRUE)
        }

        p <- p +
            geom_point(data = dplyr::filter(df, n > 0), aes(size = n)) +
            scale_color_manual(values = .category_colors(levels(df$category)), name = feature_cat) +
            scale_size_area(name = "rows", max_size = 5, breaks = .count_breaks, labels = label_comma()) +
            scale_y_continuous(labels = yLabelsScale, limits = if(isShare) c(0, NA) else NULL) +
            guides(color = guide_legend(order = 1), size = guide_legend(order = 2)) +
            labs(title = glue::glue("{feature_y} v/s {feature_x} by {feature_cat}"), x = xTitle, y = yTitle,
                 caption = lCat$caption)

        return(p)
    }

    df <- tibble::tibble(x = vPoints,
                         n = as.vector(table(vGroups)),
                         y = as.vector(tapply(y, vGroups, summarise_y)))

    p <- ggplot(df, aes(x = x, y = y))

    # the NA of an empty period breaks the line; a single point has no line
    if(nrow(df) > 1) {
        p <- p + geom_line(color = "#F37735")
    }

    p <- p +
        geom_point(data = dplyr::filter(df, n > 0), aes(size = n), color = "#F37735") +
        scale_size_area(name = "rows", max_size = 5, breaks = .count_breaks, labels = label_comma()) +
        scale_y_continuous(labels = yLabelsScale, limits = if(isShare) c(0, NA) else NULL) +
        labs(title = glue::glue("{feature_y} v/s {feature_x}"), x = xTitle, y = yTitle)

    return(p)
}


# Stops unless x is a Date or numerical column
.check_x <- function(x, feature_x) {
    if(inherits(x, "POSIXt")) {
        stop(glue::glue("`{feature_x}` is a date-time; convert it to Date first, e.g. with as.Date()"), call. = FALSE)
    }
    if(!inherits(x, "Date") && !is.numeric(x)) {
        stop(glue::glue("`{feature_x}` must be a Date or numerical column"), call. = FALSE)
    }
}


# Groups of a Date or numerical x for a trend: Dates by dateUnit, numbers by
# value or, with more than nBins values, by quantile bins. Returns the group of
# each value, the position of each group on the x axis (the start of a period
# or the median of a bin) and the axis title.
.x_groups <- function(x, feature_x, dateUnit, nBins) {
    xTitle <- feature_x
    if(inherits(x, "Date")) {
        vGroups <- cut(x, breaks = dateUnit)
        vPoints <- as.Date(levels(vGroups))
        xTitle <- glue::glue("{feature_x} (by {dateUnit})")
    } else {
        if(dplyr::n_distinct(x) > nBins) {
            vGroups <- .quantile_bins(x, nBins)
            xTitle <- glue::glue("{feature_x} ({nlevels(vGroups)} bins)")
        } else {
            vGroups <- factor(x)
        }
        vPoints <- as.vector(tapply(x, vGroups, median))
    }
    return(list(group = vGroups, points = vPoints, title = xTitle))
}


# Categories as a factor ordered by number of rows, largest first, unless x is
# an ordered factor. Missing values become "(missing)". Categories with less
# than minShare of the rows are grouped into "Other" if there are at least two
# of them; the caption says how many were.
.group_categories <- function(x, minShare) {
    vOrder <- if(is.ordered(x)) {levels(x)} else {NULL}
    vValues <- as.character(x)
    vValues[is.na(vValues)] <- "(missing)"

    vCounts <- table(vValues)
    vRare <- setdiff(names(vCounts)[vCounts / length(vValues) < minShare], "(missing)")
    if(length(vRare) < 2) {
        vRare <- character(0)
    }
    vValues[vValues %in% vRare] <- "Other"

    vCounts <- table(vValues)
    vMain <- setdiff(names(vCounts), c("Other", "(missing)"))
    vMain <- if(is.null(vOrder)) {
        vMain[order(-vCounts[vMain], vMain)]
    } else {
        intersect(vOrder, vMain)
    }
    vLevels <- c(vMain, intersect(c("Other", "(missing)"), names(vCounts)))

    caption <- NULL
    if(length(vRare) > 0) {
        caption <- glue::glue("Other: {length(vRare)} categories with less than {scales::percent(minShare)} of rows each")
    }
    return(list(category = factor(vValues, levels = vLevels), caption = caption))
}


# Colors of categories: the metro palette, or the heatmap palette for two,
# with "Other" in grey and "(missing)" in light grey
.category_colors <- function(vLevels) {
    vMain <- setdiff(vLevels, c("Other", "(missing)"))
    vMainColors <- if(length(vMain) == 2) {
        plot_colors("heatmap", n = 2)
    } else if(length(vMain) > 0) {
        plot_colors("metro", n = length(vMain))
    } else {
        character(0)
    }
    vColors <- c(set_names(vMainColors, vMain), "Other" = "grey60", "(missing)" = "grey80")
    return(vColors[vLevels])
}


#' Composition of a category over time or along a number
#'
#' MULTIVARIATE (date or numerical-categorical): how the mix of categories of
#' `feature_cat` changes along `feature_x`, as the share of rows (`shares =
#' TRUE`) or the number of rows in each category. Use shares when only the
#' relative sizes matter, and counts when the totals matter too. A change in
#' the mix, e.g. between older and newer data, can explain a change in a
#' target.
#'
#' `feature_x` is grouped as in [eda_plot_trend()]: a Date by `dateUnit`, a
#' number by value or, with more than `nBins` values, by quantile bins.
#' Periods with no rows are left out, and the caption says how many. With
#' `geomType = "auto"`, up to 12 periods are drawn as stacked columns and more
#' as a stacked area.
#'
#' Categories are stacked by their number of rows, the largest at the bottom,
#' unless `feature_cat` is an ordered factor. Categories with less than
#' `minShare` of the rows are grouped into a grey `"Other"`, and missing values
#' of `feature_cat` get a light grey `"(missing)"`. Shares of a period with
#' fewer than `minCount` rows can swing widely, so with `shares = TRUE` such
#' periods are faded and counted in the caption. Rows where `feature_x` is
#' missing are dropped.
#'
#' @inheritParams eda_plot_trend
#' @param feature_cat Name of the categorical column whose mix is shown.
#' @param shares If `TRUE`, show the share of rows in each category, otherwise
#'   the number of rows.
#' @param minCount With `shares = TRUE`, periods with fewer rows than this are
#'   faded. Use `1` to fade none.
#' @param geomType `"area"` for a stacked area, `"column"` for stacked columns,
#'   or `"auto"` to choose by the number of periods.
#'
#' @return A ggplot object. Its data has one row per period and category with
#'   the position `x`, the number of rows `n`, the `share` of the period's rows,
#'   the period's number of rows `n_period`, and `thin`, which is `TRUE` for a
#'   period with fewer than `minCount` rows.
#' @family EDA plots
#' @export
#'
#' @examples
#' # how often ozone was low, medium, high or missing in each month of 1973
#' dfAir <- transform(airquality, date = as.Date(paste(1973, Month, Day, sep = "-")),
#'                    ozone = cut(Ozone, c(0, 30, 70, Inf), labels = c("low", "medium", "high"),
#'                                ordered_result = TRUE))
#' eda_plot_composition(dfAir, "date", "ozone")
#'
#' # counts of car classes in each model year
#' eda_plot_composition(ggplot2::mpg, "year", "class", shares = FALSE, minShare = 0.1)
eda_plot_composition <- function(dfInput, feature_x, feature_cat, shares = TRUE,
                                 dateUnit = c("month", "day", "week", "quarter", "year"),
                                 nBins = 30, minShare = 0.05, minCount = 10,
                                 geomType = c("auto", "area", "column")) {
    dateUnit <- match.arg(dateUnit)
    geomType <- match.arg(geomType)

    vUnknown <- setdiff(c(feature_x, feature_cat), names(dfInput))
    if(length(vUnknown) > 0) {
        stop(glue::glue("Not in `dfInput`: {paste0('`', vUnknown, '`', collapse = ', ')}"), call. = FALSE)
    }

    x <- dfInput[[feature_x]]
    .check_x(x, feature_x)
    hasX <- !is.na(x)
    if(!any(hasX)) {
        stop(glue::glue("`{feature_x}` has no non-missing values"), call. = FALSE)
    }

    lGroups <- .x_groups(x[hasX], feature_x, dateUnit, nBins)
    lCat <- .group_categories(dfInput[[feature_cat]][hasX], minShare)

    df <- tibble::tibble(group = lGroups$group, category = lCat$category) %>%
        count(group, category, .drop = FALSE) %>%
        group_by(group) %>%
        mutate(n_period = sum(n)) %>%
        ungroup()

    nEmpty <- dplyr::n_distinct(df$group[df$n_period == 0])

    # the largest category is the last level, so it is stacked at the bottom;
    # it keeps the first color, as in eda_plot_trend()
    df <- df %>%
        dplyr::filter(n_period > 0) %>%
        mutate(x = lGroups$points[as.integer(group)],
               share = n / n_period,
               thin = n_period < minCount,
               category = fct_rev(category)) %>%
        select(x, category, n, share, n_period, thin)

    vX <- sort(unique(df$x))
    if(geomType == "auto") {
        geomType <- if(length(vX) <= 12) "column" else "area"
    }

    vCaption <- lCat$caption
    aesY <- if(shares) {aes(y = share)} else {aes(y = n)}

    p <- ggplot(df, aes(x = x, fill = category))
    if(geomType == "area") {
        p <- p + geom_area(aesY, color = "white", linewidth = 0.2)
    } else {
        p <- p + geom_col(aesY, color = "white", linewidth = 0.2)
        if(!inherits(vX, "Date")) {
            # one tick per column, e.g. at the years 1999 and 2008
            p <- p + scale_x_continuous(breaks = vX)
        }
    }

    if(shares && any(df$thin)) {
        # fade each thin period from halfway to the previous one to halfway to
        # the next one
        vMid <- (as.numeric(vX[-1]) + as.numeric(vX[-length(vX)])) / 2
        vHalf <- if(length(vX) > 1) {diff(range(as.numeric(vX))) / (2 * (length(vX) - 1))} else {0.5}
        vLower <- c(as.numeric(vX[1]) - vHalf, vMid)
        vUpper <- c(vMid, as.numeric(vX[length(vX)]) + vHalf)
        isThin <- vX %in% df$x[df$thin]
        dfThin <- tibble::tibble(xmin = vLower[isThin], xmax = vUpper[isThin])
        if(inherits(vX, "Date")) {
            dfThin <- mutate(dfThin, xmin = as.Date(xmin), xmax = as.Date(xmax))
        }
        p <- p + geom_rect(data = dfThin, aes(xmin = xmin, xmax = xmax), ymin = -Inf, ymax = Inf,
                           fill = "white", alpha = 0.6, inherit.aes = FALSE)
        vCaption <- c(vCaption, glue::glue("{sum(isThin)} of {length(vX)} periods have fewer than {minCount} rows (faded)"))
    }
    if(nEmpty > 0) {
        vCaption <- c(vCaption, glue::glue("{nEmpty} periods with no rows left out"))
    }

    p <- p +
        scale_fill_manual(values = .category_colors(rev(levels(df$category))), name = feature_cat) +
        labs(title = glue::glue("{feature_cat} by {feature_x}"),
             x = lGroups$title,
             caption = if(length(vCaption) > 0) paste(vCaption, collapse = "; ") else NULL)

    if(shares) {
        p <- p +
            scale_y_continuous(labels = scales::label_percent(), expand = expansion(mult = 0)) +
            labs(y = "Share of rows")
    } else {
        p <- p +
            scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.05))) +
            labs(y = "Rows")
    }
    return(p)
}


# Legend breaks for row counts: whole numbers within the limits
.count_breaks <- function(limits) {
    vBreaks <- unique(round(pretty(limits, n = 4)))
    return(vBreaks[vBreaks >= limits[1] & vBreaks <= limits[2]])
}


# A yes/no column as a logical vector that is TRUE where it equals `event` and
# NA where it is missing, with the event as text. `event = NULL` is the last
# level of a factor, or the larger value of any other column.
.binary_target <- function(dfInput, feature_y, event = NULL) {
    y <- dfInput[[feature_y]]
    isZeroOne <- is.numeric(y) && all(y[!is.na(y)] %in% c(0, 1))

    if(!(is.factor(y) || is.character(y) || is.logical(y) || isZeroOne)) {
        stop(glue::glue("`{feature_y}` must be a factor, character, logical or 0/1 column"), call. = FALSE)
    }

    vValues <- as.character(y)
    vLevels <- as.character(if(is.factor(y)) levels(y) else sort(unique(y)))
    vLevels <- intersect(vLevels, vValues[!is.na(vValues)])

    if(length(vLevels) != 2) {
        stop(glue::glue("`{feature_y}` must have exactly two distinct non-missing values, not {length(vLevels)}"),
             call. = FALSE)
    }

    if(is.null(event)) {
        event <- vLevels[2]
    }
    event <- as.character(event)
    if(length(event) != 1 || !event %in% vLevels) {
        stop(glue::glue("`event` must be one of the values of `{feature_y}`: ",
                        "\"{vLevels[1]}\" or \"{vLevels[2]}\""), call. = FALSE)
    }

    return(list(is_event = vValues == event, event = event))
}


# Wilson score interval of k events in n rows, the same as that of
# prop.test(k, n, correct = FALSE)
.wilson_interval <- function(k, n, level = 0.95) {
    z <- stats::qnorm(1 - (1 - level) / 2)
    p <- k / n
    center <- p + z^2 / (2 * n)
    halfWidth <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
    scaleBy <- 1 + z^2 / n
    return(list(lower = pmax((center - halfWidth) / scaleBy, 0),
                upper = pmin((center + halfWidth) / scaleBy, 1)))
}


# Quantile bins of a numerical vector as a factor whose levels are the range of
# values in each bin. Tied quantiles are merged, giving fewer bins.
.quantile_bins <- function(x, nBins) {
    vBreaks <- unique(stats::quantile(x, probs = seq(0, 1, length.out = nBins + 1), na.rm = TRUE, names = FALSE))
    vBins <- cut(x, breaks = vBreaks, include.lowest = TRUE, labels = FALSE)
    vMin <- tapply(x, vBins, min)
    vMax <- tapply(x, vBins, max)
    return(factor(vBins, levels = names(vMin), labels = .range_labels(vMin, vMax)))
}


# Labels of ranges, e.g. "0.2\u20130.4". Values have 3 significant digits, or more
# if needed to show all digits before the decimal point, to tell the ends of a
# range apart, or to tell two ranges apart. Thousands are only separated when
# some value has 5 digits or more, so that years are written as 1960.
.range_labels <- function(vMin, vMax) {
    bigMark <- if(max(abs(c(vMin, vMax))) >= 10000) "," else ""
    formatValues <- function(v, nDigits) {
        nWhole <- floor(log10(abs(v))) + 1
        v <- signif(v, pmin(pmax(nDigits, nWhole), 15))
        vapply(v, format, character(1), digits = 15, scientific = 10, big.mark = bigMark)
    }

    for(nDigits in 3:15) {
        vFrom <- formatValues(vMin, nDigits)
        vTo <- formatValues(vMax, nDigits)
        vLabels <- paste0(vFrom, "\u2013", vTo)
        if(!anyDuplicated(vLabels) && all(vFrom != vTo | vMin == vMax)) break
    }
    return(make.unique(vLabels, sep = " "))
}


#' Scatter plots of a target against transforms of a feature
#'
#' BIVARIATE (numerical-numerical): one panel per transform of `feature_x`,
#' scattered against `feature_y` with a linear fit. Each panel is labelled
#' with the \eqn{R^2} of a linear regression of `feature_y` (log10 when
#' `yLog = TRUE`) on the transformed `feature_x`, so the transform that makes
#' the relationship most linear stands out.
#'
#' Non-positive `feature_x` values are dropped for `"log"`, negative ones for
#' `"sqrt"`, and non-positive `feature_y` values when `yLog = TRUE`. The
#' caption says how many were dropped.
#'
#' @inheritParams eda_plot_scatter_cat
#' @param transforms Transforms of `feature_x` to compare: any of
#'   `"identity"`, `"log"` (natural log), `"sqrt"` and `"cuberoot"`.
#'
#' @return A ggplot object. Its data has an `r_squared` column with the
#'   \eqn{R^2} of each transform.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_transforms(ggplot2::diamonds, "carat", "price")
#' eda_plot_transforms(mtcars, "hp", "mpg", transforms = c("identity", "log"),
#'                     yLog = FALSE, alpha = 0.6)
eda_plot_transforms <- function(dfInput, feature_x, feature_y,
                                transforms = c("identity", "log", "sqrt", "cuberoot"),
                                yLog = TRUE, alpha = 0.1) {
    transforms <- match.arg(transforms, several.ok = TRUE)

    if(!is.numeric(dfInput[[feature_x]])) {
        stop(glue::glue("`{feature_x}` must be a numerical column"), call. = FALSE)
    }

    lTransforms <- list(identity = function(x) x,
                        log = log,
                        sqrt = sqrt,
                        cuberoot = function(x) sign(x) * abs(x)^(1/3))
    vLabels <- c(identity = feature_x,
                 log = paste0("log(", feature_x, ")"),
                 sqrt = paste0("sqrt(", feature_x, ")"),
                 cuberoot = paste0("cuberoot(", feature_x, ")"))

    df0 <- data.frame(x = dfInput[[feature_x]], y = dfInput[[feature_y]]) %>%
        drop_na()

    vCaption <- character(0)
    if(yLog && any(df0$y <= 0)) {
        vCaption <- c(vCaption, glue::glue("{sum(df0$y <= 0)} non-positive {feature_y} values dropped for the log scale"))
        df0 <- dplyr::filter(df0, y > 0)
    }
    if("log" %in% transforms && any(df0$x <= 0)) {
        vCaption <- c(vCaption, glue::glue("{sum(df0$x <= 0)} non-positive {feature_x} values dropped for log"))
    }
    if("sqrt" %in% transforms && any(df0$x < 0)) {
        vCaption <- c(vCaption, glue::glue("{sum(df0$x < 0)} negative {feature_x} values dropped for sqrt"))
    }

    df <- dplyr::bind_rows(lapply(transforms, function(tr) {
        dfTr <- df0
        if(tr == "log") dfTr <- dplyr::filter(dfTr, x > 0)
        if(tr == "sqrt") dfTr <- dplyr::filter(dfTr, x >= 0)
        xTr <- lTransforms[[tr]](dfTr$x)
        yFit <- if(yLog) log10(dfTr$y) else dfTr$y
        tibble::tibble(transform = tr,
                       x = xTr,
                       y = dfTr$y,
                       r_squared = summary(stats::lm(yFit ~ xTr))$r.squared)
    }))

    dfLabels <- df %>%
        dplyr::distinct(transform, r_squared) %>%
        mutate(label = paste0(vLabels[transform], "\nR\u00b2 = ", sprintf("%.3f", r_squared)))

    df <- df %>%
        mutate(transform = factor(transform, levels = dfLabels$transform, labels = dfLabels$label))

    p <- ggplot(df, aes(x = x, y = y)) +
        geom_point(color = "#00AEDB", alpha = alpha) +
        geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#D11141") +
        facet_wrap(~transform, scales = "free_x") +
        coord_cartesian(ylim = range(df$y)) +
        labs(title = glue::glue("{feature_y} v/s transforms of {feature_x}"),
             x = "",
             caption = if(length(vCaption) > 0) paste(vCaption, collapse = "; ") else NULL)

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_y} (log scale)"))
    } else {
        p <- p + scale_y_continuous(name = feature_y)
    }
    return(p)
}


#' Share of the most common level of each categorical feature
#'
#' UNIVARIATE (categorical): one bar per categorical (factor, character or
#' logical) column with the share of rows in its most common level, sorted,
#' with a dashed line at `threshold`. Bars at or above the threshold are
#' highlighted in red: such near-constant features carry little information.
#' Each bar is labelled with its dominant level and with how many of its
#' levels have fewer than `minCount` rows. Missing values count as a level
#' called `"NA"`.
#'
#' @inheritParams eda_plot_histograms
#' @param threshold Share of the most common level at or above which a
#'   feature is highlighted.
#' @param minCount Levels with fewer rows than this are counted as rare.
#'
#' @return A ggplot object, or invisibly `NULL` with a message if `dfInput`
#'   has no categorical columns. Its data has one row per feature with the
#'   columns `dominant_level`, `share`, `n_levels` and `n_rare`.
#' @family EDA plots
#' @export
#'
#' @examples
#' eda_plot_category_dominance(ggplot2::mpg, threshold = 0.6)
#' eda_plot_category_dominance(ggplot2::diamonds)
eda_plot_category_dominance <- function(dfInput, threshold = 0.95, minCount = 10) {
    vCategorical <- names(dfInput)[vapply(dfInput, function(Z) is.factor(Z) | is.character(Z) | is.logical(Z), logical(1))]

    if(length(vCategorical) == 0) {
        message("No categorical features in dataset")
        return(invisible(NULL))
    }

    df <- dplyr::bind_rows(lapply(vCategorical, function(feature_cat) {
        vValues <- as.character(dfInput[[feature_cat]])
        vValues[is.na(vValues)] <- "NA"
        vCounts <- sort(table(vValues), decreasing = TRUE)
        tibble::tibble(feature = feature_cat,
                       dominant_level = names(vCounts)[1],
                       share = as.numeric(vCounts[1]) / sum(vCounts),
                       n_levels = length(vCounts),
                       n_rare = sum(vCounts < minCount))
    })) %>%
        mutate(dominated = factor(share >= threshold, levels = c(FALSE, TRUE)),
               label = paste0(dominant_level, " (", n_rare, " of ", n_levels, " levels < ", minCount, " rows)"),
               feature = fct_reorder(feature, share))

    p <- ggplot(df, aes(x = feature, y = share)) +
        geom_col(aes(fill = dominated)) +
        geom_hline(yintercept = threshold, linetype = "dashed") +
        geom_label(aes(label = label), hjust = -0.05, size = 2.8) +
        scale_fill_quant(palette = "heatmap", drop = FALSE, guide = "none") +
        scale_y_continuous(labels = scales::label_percent(), breaks = seq(0, 1, by = 0.25)) +
        expand_limits(y = c(0, 1.6)) +
        coord_flip() +
        labs(title = "Share of the most common level",
             subtitle = glue::glue("Highlighted: at least {scales::percent(threshold)} of rows in one level"),
             x = "",
             y = "share of rows")

    return(p)
}


#' Predicted versus actual values
#'
#' MODEL FIT: scatter plot of predicted against actual values with the
#' 45-degree line of perfect predictions, drawn like the fitted line of
#' [eda_plot_scatter()], and the RMSE and \eqn{R^2} in the subtitle. Points
#' above the line are over-predicted and points below it under-predicted.
#' \eqn{R^2} is the squared correlation of actual and predicted values, as in
#' `yardstick::rsq()`. With `feature_model`, each model gets its own panel and
#' its own line in the subtitle. The `nLabel` points with the largest absolute
#' error in each panel are highlighted and labelled with `feature_id`, or
#' with their row number if `feature_id` is `NULL`.
#'
#' @inheritParams eda_plot_histograms
#' @param feature_actual Name of the column of actual values (x axis).
#' @param feature_predicted Name of the column of predicted values (y axis).
#' @param feature_model Optional name of a column identifying the model, to
#'   compare several models stacked in long format.
#' @param feature_id Optional name of a column used to label the worst
#'   predictions.
#' @param nLabel Number of points with the largest absolute error to label in
#'   each panel; `0` labels none.
#' @param yLog If `TRUE`, use a log10 y axis.
#' @param labelsScale Labels for both axes, e.g. [scales::label_dollar()]. If
#'   it is a function, it also formats the RMSE.
#'
#' @return A ggplot object.
#' @family EDA plots
#' @export
#'
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' df <- data.frame(car = rownames(mtcars), mpg = mtcars$mpg, pred = fitted(fit))
#' eda_plot_predicted_vs_actual(df, "mpg", "pred", feature_id = "car")
#'
#' fit2 <- lm(mpg ~ wt, data = mtcars)
#' dfBoth <- rbind(data.frame(df, model = "wt + hp"),
#'                 data.frame(df[1:2], pred = fitted(fit2), model = "wt"))
#' eda_plot_predicted_vs_actual(dfBoth, "mpg", "pred", feature_model = "model",
#'                              feature_id = "car", nLabel = 3)
eda_plot_predicted_vs_actual <- function(dfInput, feature_actual, feature_predicted, feature_model = NULL,
                                         feature_id = NULL, nLabel = 5, xLog = FALSE, yLog = FALSE,
                                         labelsScale = waiver()) {

    df <- data.frame(actual = dfInput[[feature_actual]],
                     predicted = dfInput[[feature_predicted]],
                     model = if(is.null(feature_model)) {"all"} else {dfInput[[feature_model]]},
                     id = if(is.null(feature_id)) {seq_len(nrow(dfInput))} else {dfInput[[feature_id]]}) %>%
        drop_na(actual, predicted) %>%
        mutate(model = if(is.factor(model)) {model} else {fct_inorder(as.character(model))},
               abs_error = abs(actual - predicted))

    dfMetrics <- df %>%
        group_by(model) %>%
        summarise(rmse = sqrt(mean((actual - predicted)^2)),
                  rsq = cor(actual, predicted)^2,
                  .groups = "drop")

    vRmse <- if(is.function(labelsScale)) {labelsScale(dfMetrics$rmse)} else {prettyNum(signif(dfMetrics$rmse, 3), big.mark = ",")}
    vMetrics <- paste0("RMSE = ", vRmse, ", R\u00b2 = ", sprintf("%.3f", dfMetrics$rsq))
    if(!is.null(feature_model)) {
        vMetrics <- paste0(dfMetrics$model, ": ", vMetrics)
    }

    dfLabel <- df %>%
        group_by(model) %>%
        dplyr::slice_max(abs_error, n = nLabel, with_ties = FALSE) %>%
        ungroup()

    vValues <- c(df$actual, df$predicted)
    if(xLog | yLog) {
        vRange <- range(vValues[vValues > 0])
        dfLine <- data.frame(v = exp(seq(log(vRange[1]), log(vRange[2]), length.out = 100)))
    } else {
        vRange <- range(vValues)
        dfLine <- data.frame(v = vRange)
    }

    p <- ggplot(df, aes(x = actual, y = predicted)) +
        geom_point(color = "#00AEDB", alpha = 0.5) +
        geom_line(data = dfLine, aes(x = v, y = v), color = "#D11141", linewidth = 1) +
        expand_limits(x = vRange, y = vRange) +
        labs(title = glue::glue("Predicted v/s actual {feature_actual}"),
             subtitle = paste(vMetrics, collapse = "\n"))

    if(nrow(dfLabel) > 0) {
        p <- p +
            geom_point(data = dfLabel, color = "#D11141") +
            ggrepel::geom_label_repel(data = dfLabel, aes(label = id), size = 2.8,
                                      max.overlaps = Inf, seed = 1)
    }

    if(!is.null(feature_model)) {
        p <- p + facet_wrap(~model)
    }

    if(xLog) {
        p <- p + scale_x_log10(name = glue::glue("actual {feature_actual} (log scale)"), labels = labelsScale)
    } else {
        p <- p + scale_x_continuous(name = glue::glue("actual {feature_actual}"), labels = labelsScale)
    }

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("predicted {feature_actual} (log scale)"), labels = labelsScale)
    } else {
        p <- p + scale_y_continuous(name = glue::glue("predicted {feature_actual}"), labels = labelsScale)
    }

    return(p)
}


#' Residual plots of a linear model
#'
#' MODEL FIT: the four diagnostic plots of [stats::plot.lm()] as one ggplot,
#' in the theme of the other plots instead of base graphics:
#'
#' 1. Residuals vs Fitted: a trend in the smooth suggests a missing
#'    non-linear term.
#' 2. Normal Q-Q: standardized residuals against normal quantiles, with a line
#'    through the quartiles; departures in the tails mean heavy tails or skew.
#' 3. Scale-Location: the square root of the absolute standardized residuals
#'    against fitted values; a rising smooth means the variance grows with
#'    the fit.
#' 4. Residuals vs Leverage: standardized residuals against leverage, with
#'    dashed contours where Cook's distance is 0.5 and 1; points beyond them
#'    pull the fit.
#'
#' As in [stats::plot.lm()], the smooths in the first and third panels are
#' [stats::lowess()] curves, the fitted values are on the scale of the linear
#' predictor, and the `nLabel`
#' most extreme points of each panel are labelled: by absolute residual in
#' the first three panels and by Cook's distance in the last.
#'
#' @param lmModel A model fitted with [stats::lm()], or a [stats::glm()] (its
#'   residuals are deviance residuals).
#' @param which Which of the four panels to draw, a subset of `1:4`.
#' @param nLabel Number of points to label in each panel; `0` labels none.
#' @param vLabels Optional labels for the observations, one per residual,
#'   e.g. an ID column. If `NULL`, the row names of the model data are used.
#' @param alpha Point transparency.
#' @param plotTitle Plot title. If `NULL`, "Residual plots" is used, with the
#'   model formula as subtitle.
#'
#' @return A ggplot object with one panel per plot. Its data has one row per
#'   observation and panel, with the panel's `x` and `y` values.
#' @family EDA plots
#' @export
#'
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' eda_plot_residuals(fit)
#' eda_plot_residuals(fit, which = c(1, 4), nLabel = 2)
#'
#' fitDiamonds <- lm(log(price) ~ log(carat) + cut + color + clarity,
#'                   data = ggplot2::diamonds)
#' eda_plot_residuals(fitDiamonds, alpha = 0.05, nLabel = 0)
eda_plot_residuals <- function(lmModel, which = 1:4, nLabel = 3, vLabels = NULL,
                               alpha = 0.5, plotTitle = NULL) {

    if(!inherits(lmModel, "lm")) {
        stop("`lmModel` must be a model fitted with lm() or glm()", call. = FALSE)
    }
    which <- sort(unique(which))
    if(length(which) == 0 || !all(which %in% 1:4)) {
        stop("`which` must be a subset of 1:4", call. = FALSE)
    }

    vResid <- stats::residuals(lmModel)
    vFitted <- stats::predict(lmModel)
    vStdResid <- stats::rstandard(lmModel)
    vLeverage <- stats::hatvalues(lmModel)
    vCooks <- stats::cooks.distance(lmModel)
    nObs <- length(vResid)

    if(is.null(vLabels)) {
        vLabels <- names(vResid) %||% as.character(seq_len(nObs))
    } else if(length(vLabels) != nObs) {
        stop(glue::glue("`vLabels` must have one label per residual ({nObs})"), call. = FALSE)
    }

    vPanels <- c("Residuals vs Fitted\ny: residuals, x: fitted values",
                 "Normal Q-Q\ny: standardized residuals, x: theoretical quantiles",
                 "Scale-Location\ny: sqrt(|standardized residuals|), x: fitted values",
                 "Residuals vs Leverage\ny: standardized residuals, x: leverage")

    # x, y and the ordering used to pick the points to label, per panel
    lPanels <- list(
        data.frame(x = vFitted, y = vResid, rank = abs(vResid)),
        data.frame(x = stats::qnorm(stats::ppoints(nObs))[order(order(vStdResid))], y = vStdResid,
                   rank = abs(vStdResid)),
        data.frame(x = vFitted, y = sqrt(abs(vStdResid)), rank = abs(vStdResid)),
        data.frame(x = vLeverage, y = vStdResid, rank = vCooks)
    )

    df <- dplyr::bind_rows(lapply(which, function(i) {
        lPanels[[i]] %>%
            mutate(panel = vPanels[i], id = vLabels)
    })) %>%
        dplyr::filter(is.finite(x), is.finite(y)) %>%
        mutate(panel = factor(panel, levels = vPanels[which]))

    dfLabel <- df %>%
        group_by(panel) %>%
        dplyr::slice_max(rank, n = nLabel, with_ties = FALSE) %>%
        ungroup()

    # lowess smooths, as panel.smooth() draws them
    dfSmooth <- dplyr::bind_rows(lapply(split(df, df$panel, drop = TRUE), function(dfPanel) {
        if(!as.character(dfPanel$panel[1]) %in% vPanels[c(1, 3)] || nrow(dfPanel) < 3) return(NULL)
        data.frame(panel = dfPanel$panel[1], stats::lowess(dfPanel$x, dfPanel$y, f = 2/3, iter = 3))
    }))

    p <- ggplot(df, aes(x = x, y = y))

    if(any(c(1, 4) %in% which)) {
        dfZero <- data.frame(panel = factor(vPanels[intersect(c(1, 4), which)], levels = levels(df$panel)))
        p <- p + geom_hline(data = dfZero, aes(yintercept = 0), linetype = "dotted", color = "grey50")
    }

    p <- p +
        geom_point(color = "#00AEDB", alpha = alpha) +
        facet_wrap(~panel, scales = "free", ncol = min(2, length(which))) +
        scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
        labs(title = plotTitle %||% "Residual plots",
             subtitle = if(is.null(plotTitle)) {.short_formula(lmModel)} else {NULL},
             x = "", y = "")

    if(nrow(dfSmooth) > 0) {
        p <- p + geom_line(data = dfSmooth, color = "#D11141", linewidth = 1)
    }

    if(2 %in% which) {
        vQuartiles <- stats::quantile(vStdResid[is.finite(vStdResid)], c(0.25, 0.75), names = FALSE)
        slope <- diff(vQuartiles) / diff(stats::qnorm(c(0.25, 0.75)))
        dfQQ <- data.frame(panel = factor(vPanels[2], levels = levels(df$panel)),
                           slope = slope,
                           intercept = vQuartiles[1] - slope * stats::qnorm(0.25))
        p <- p + geom_abline(data = dfQQ, aes(slope = slope, intercept = intercept),
                             linetype = "dashed", color = "#D11141", linewidth = 1)
    }

    if(4 %in% which) {
        dfCook <- .cooks_contours(vLeverage, vStdResid, lmModel$rank, vPanels[4], levels(df$panel))
        if(nrow(dfCook) > 0) {
            dfCookLabel <- dfCook %>%
                group_by(level, side) %>%
                dplyr::slice_max(x, n = 1, with_ties = FALSE) %>%
                ungroup()
            p <- p +
                geom_line(data = dfCook, aes(group = interaction(level, side)),
                          linetype = "dashed", color = "grey50") +
                geom_text(data = dfCookLabel, aes(label = level), color = "grey50", size = 2.5,
                          hjust = 1, vjust = -0.4)
        }
    }

    if(nrow(dfLabel) > 0) {
        p <- p +
            geom_point(data = dfLabel, color = "#D11141") +
            ggrepel::geom_text_repel(data = dfLabel, aes(label = id), size = 2.8,
                                     max.overlaps = Inf, seed = 1)
    }

    return(p)
}

# Lines where Cook's distance is 0.5 and 1 in the residuals vs leverage panel,
# kept within the range of the standardized residuals so they don't stretch
# the axis.
.cooks_contours <- function(vLeverage, vStdResid, nCoef, panelLabel, panelLevels) {
    vLeverage <- vLeverage[is.finite(vLeverage) & vLeverage > 0 & vLeverage < 1]
    if(length(vLeverage) == 0 || is.null(nCoef)) return(data.frame())
    yMax <- max(abs(vStdResid[is.finite(vStdResid)]))
    vH <- seq(min(vLeverage), max(vLeverage), length.out = 101)

    dfCook <- expand.grid(x = vH, level = c(0.5, 1), side = c(-1, 1)) %>%
        mutate(y = side * sqrt(level * nCoef * (1 - x) / x),
               panel = factor(panelLabel, levels = panelLevels)) %>%
        dplyr::filter(abs(y) <= yMax)
    return(dfCook)
}

# The model formula as one line, shortened if long.
.short_formula <- function(lmModel) {
    vFormula <- paste(trimws(deparse(stats::formula(lmModel))), collapse = " ")
    if(nchar(vFormula) > 90) vFormula <- paste0(substr(vFormula, 1, 87), "...")
    return(vFormula)
}
