vIris <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
# unequal classes: 50 setosa, 10 versicolor, 50 virginica
dfIris <- iris[c(1:60, 101:150), ]

test_that("eda_plot_density_by_class builds", {
    expect_buildable(eda_plot_density_by_class(iris, vIris, "Species"))
    expect_buildable(eda_plot_density_by_class(tibble::as_tibble(mtcars), c("wt", "hp"), "am", nCols = 1))
})

test_that("each curve is the density of its own class", {
    b <- ggplot2::ggplot_build(eda_plot_density_by_class(dfIris, vIris, "Species"))$data[[1]]
    expect_equal(nrow(b), 512 * 4 * 3)
    for(i in seq_along(vIris)) {
        x <- dfIris[[vIris[i]]]
        for(j in 1:3) {
            d <- stats::density(x[as.integer(dfIris$Species) == j], from = min(x), to = max(x), n = 512)
            drawn <- b[b$PANEL == i & b$group == j, ]
            expect_equal(drawn$x, d$x)
            expect_equal(drawn$y, d$y, info = paste(vIris[i], levels(iris$Species)[j]))
        }
    }
})

test_that("panels follow the order of vFeaturesNum", {
    vFeatures <- c("Sepal.Width", "Petal.Length", "Petal.Width", "Sepal.Length")
    p <- eda_plot_density_by_class(iris, vFeatures, "Species", nCols = 4)
    expect_s3_class(p$facet, "FacetWrap")
    layout <- ggplot2::ggplot_build(p)$layout$layout
    expect_equal(as.character(layout$feature), vFeatures)
    expect_equal(layout$COL, 1:4)
    # each panel has its own x range
    expect_length(unique(layout$SCALE_X), 4)
    expect_length(unique(layout$SCALE_Y), 4)
})

test_that("categories keep their level order and color in every panel", {
    vLevels <- c("virginica", "setosa", "versicolor")
    df <- transform(iris, Species = factor(Species, levels = vLevels))
    p <- eda_plot_density_by_class(df, vIris, "Species")
    expect_equal(levels(p$data$category), vLevels)

    b <- ggplot2::ggplot_build(p)
    vColors <- quant_pal("metro")(3)
    expect_equal(b$plot$scales$get_scales("fill")$get_limits(), vLevels)
    expect_equal(b$data[[1]]$fill, vColors[b$data[[1]]$group])
    expect_equal(b$data[[1]]$colour, vColors[b$data[[1]]$group])
    expect_true(all(b$data[[1]]$alpha == 0.4))
})

test_that("two categories use the heatmap palette", {
    vHeatmap <- get_palettes()$heatmap
    b <- ggplot2::ggplot_build(eda_plot_density_by_class(mtcars, c("wt", "hp"), "am"))$data[[1]]
    expect_equal(b$fill, vHeatmap[b$group])

    # an unused level doesn't count
    df <- iris[iris$Species != "setosa", ]
    p <- eda_plot_density_by_class(df, vIris, "Species")
    expect_equal(levels(p$data$category), c("versicolor", "virginica"))
    expect_setequal(ggplot2::ggplot_build(p)$data[[1]]$fill, vHeatmap)
})

test_that("the legend is on top and the y axis has no labels", {
    p <- eda_plot_density_by_class(iris, vIris, "Species")
    expect_equal(p$theme$legend.position, "top")
    expect_s3_class(p$theme$axis.text.y, "element_blank")
    expect_equal(p$scales$get_scales("fill")$name, "Species")
    expect_equal(p$scales$get_scales("colour")$name, "Species")
})

test_that("a single feature has no facets and is named on the axis", {
    p <- eda_plot_density_by_class(iris, "Petal.Length", "Species")
    expect_s3_class(p$facet, "FacetNull")
    expect_equal(p$labels$x, "Petal.Length")
    expect_equal(as.character(p$labels$title), "Distribution of Petal.Length by Species")
    expect_buildable(p)
})

test_that("titles follow the inputs", {
    p <- eda_plot_density_by_class(iris, vIris, "Species")
    expect_equal(as.character(p$labels$title), "Distributions of numerical features by Species")
    expect_equal(eda_plot_density_by_class(iris, vIris, "Species", plotTitle = "Iris")$labels$title, "Iris")
    expect_equal(eda_plot_density_by_class(iris, vIris[1], "Species", plotTitle = "Iris")$labels$title, "Iris")
})

test_that("missing feature values are dropped from their own panel only", {
    df <- iris
    df$Sepal.Length[1:5] <- NA
    p <- eda_plot_density_by_class(df, vIris, "Species")
    expect_equal(as.vector(table(p$data$feature)), c(145, 150, 150, 150))
    expect_null(p$labels$caption)
    expect_no_warning(ggplot2::ggplot_build(p))
})

test_that("rows with a missing category are dropped and counted", {
    df <- iris
    df$Species[c(1, 60, 150)] <- NA
    p <- eda_plot_density_by_class(df, vIris, "Species")
    expect_equal(as.character(p$labels$caption), "3 rows with missing Species dropped")
    expect_equal(p$data, eda_plot_density_by_class(iris[-c(1, 60, 150), ], vIris, "Species")$data)

    # also when NA is stored as a level
    p2 <- eda_plot_density_by_class(transform(df, Species = addNA(Species)), vIris, "Species")
    expect_equal(as.character(p2$labels$caption), "3 rows with missing Species dropped")
    expect_equal(levels(p2$data$category), levels(iris$Species))
})

test_that("columns named like the plot data are handled", {
    df <- data.frame(value = 1:20, category = 20:1, feature = rep(c("a", "b"), 10))
    p <- eda_plot_density_by_class(df, c("value", "category"), "feature")
    expect_equal(levels(p$data$category), c("a", "b"))
    expect_buildable(p)
})

test_that("eda_plot_density_by_class rejects bad inputs", {
    df <- transform(iris, size = "big")
    expect_error(eda_plot_density_by_class(df, c(vIris, "size"), "Species"), "must be numerical.*`size`")
    expect_error(eda_plot_density_by_class(df, c("Species", vIris, "size"), "Species"), "`Species`, `size`")
    expect_error(eda_plot_density_by_class(iris, c(vIris, "nope"), "Species"), "Not in `dfInput`: `nope`")
    expect_error(eda_plot_density_by_class(iris, vIris, "nope"), "Not in `dfInput`: `nope`")
})
