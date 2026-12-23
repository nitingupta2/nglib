# nglib 1.6.0

New EDA plot:

* `eda_plot_composition()`: how the mix of a categorical feature changes over
  time or along a number, as shares (stacked 100% area or columns) or counts.
  Periods with too few rows for reliable shares are faded.

Changes:

* `eda_plot_trend()` has new last arguments `feature_cat`, to draw one line
  per category, and `minShare`.
* In both, categories with less than `minShare` of the rows (5% by default)
  are grouped into a grey "Other", and missing values get a "(missing)"
  category of their own.

# nglib 1.5.0

New EDA plots:

* `eda_plot_rate()`: the share of rows where a yes/no target equals `event`,
  for each category or quantile bin of a feature, with 95% Wilson intervals
  and a dashed line at the overall rate. Row counts are in the axis labels,
  groups with fewer than `minCount` rows are grey, and missing values of the
  feature get a bar of their own.
* `eda_plot_density_by_class()`: one panel per numerical feature with the
  density curves of each category overlaid, to show which features separate
  the classes. Every curve is scaled to its own class, so small classes stay
  visible.
* `eda_plot_trend()`: the median or mean of a target, or the share of a yes/no
  target, over time or along a number. Points are sized by the number of rows
  and periods with no rows break the line.

Changes:

* `eda_plot_scatter()` has a new last argument `nBins`. When it is set, the
  number of rows in each small square is drawn instead of individual points,
  so large data sets don't merge into a solid block. Without it, the plot is
  unchanged.
* `eda_plot_bar()` and `eda_plot_heatmap()` have a new last argument
  `summaryFun`, to show the mean instead of the median. Use it for a yes/no
  (logical or 0/1) column, whose mean is the rate; they now give a message
  when the median of such a column is used.
* `eda_plot_target_correlations()` accepts a factor, character or logical
  target with two values, converted to 0/1. The new last argument `event`
  chooses the value that counts as 1.

Bug fixes:

* `eda_plot_box_by_bins()` rounded the ranges in its bin labels to 3
  significant digits, so years were shown as "1,960-1,960". Whole numbers are
  now shown in full, thousands are only separated when some value has 5 digits
  or more, and decimals are added when two labels would look the same.
* `eda_plot_scatter()` ignored `xLimits` and `xLabelsScale` unless
  `xLog = TRUE`. They now always apply when a single feature is plotted.

# nglib 1.4.1

Bug fixes:

* `eda_plot_stacked_bar()` drew wrong proportions whenever the categories of
  `feature_cat2` differed in overall size: common categories were shrunk and
  rare ones enlarged. Segments are now the shares within each bar. Charts made
  with earlier versions should be regenerated.
* `eda_plot_stacked_bar()` now draws missing values of `feature_cat2` in grey
  instead of leaving a gap, gives a numeric `feature_cat1` one axis label per
  category, and titles the axis "Proportion".

# nglib 1.4.0

Dependency updates:

* Requires R >= 4.2.0 (was 4.1.0), the minimum that 'visdat' now needs.
* Every package dependency now has a minimum version, set to the current
  release the package is tested against: 'tidyverse' 2.0.0, 'ggplot2' 4.0.5,
  'dplyr' 1.2.1, 'tidyr' 1.3.2, 'purrr' 1.3.0, 'forcats' 1.0.1,
  'magrittr' 2.0.5, 'scales' 1.4.0, 'glue' 1.8.1, 'rlang' 1.3.0,
  'ggridges' 0.5.7, 'ggrepel' 0.9.8, 'stringr' 1.6.0, 'tibble' 3.3.1,
  'visdat' 0.6.1 and, for tests, 'testthat' 3.3.2.
* Documentation regenerated with 'roxygen2' 8.1.2.

# nglib 1.3.0

New EDA plot:

* `eda_plot_residuals()`: the four residual plots of a linear model that
  `plot(lm)` draws (residuals vs fitted, normal Q-Q, scale-location, and
  residuals vs leverage with Cook's distance contours) as one ggplot in the
  package theme, labelling the most extreme points as `plot.lm()` does.

Changes:

* `eda_plot_actual_vs_predicted()` is renamed `eda_plot_predicted_vs_actual()`
  and now plots predicted values (y) against actual values (x). Its
  45-degree line is drawn like the fitted line of `eda_plot_scatter()`:
  solid, red and over the points. The old name is removed.
* Labels of individual points in `eda_plot_scatter()`,
  `eda_plot_predicted_vs_actual()` and `eda_plot_residuals()` are placed
  with 'ggrepel' so they don't overlap. 'ggrepel' is a new import.

# nglib 1.2.0

New EDA plots:

* `eda_plot_target_correlations()`: sorted bars of the correlation of every
  numerical feature with a target, red for negative and blue for positive.
  Pearson or Spearman, with `minAbsCor` and `nTop` filters. Useful when a
  correlation matrix has too many features to read.
* `eda_plot_box_by_bins()`: box plots of a target by category within
  quantile bins of a numerical confounder, to show a category's effect with
  the confounder held roughly constant.
* `eda_plot_transforms()`: a target against the identity, log, square root
  and cube root of a feature, each panel labelled with the R-squared of a
  linear fit, so the most linear transform stands out.
* `eda_plot_category_dominance()`: the share of the most common level of
  every categorical feature, highlighting near-constant features above a
  threshold and counting rare levels.
* `eda_plot_actual_vs_predicted()`: actual against predicted values with a
  45-degree line, RMSE and R-squared in the subtitle, one panel per model,
  and the worst predictions labelled.
* `eda_plot_association_matrix()` and `association_matrix()`: association
  between features of every type, which `eda_plot_correlation_matrix()`
  limits to numerical ones. Numerical pairs use Pearson or Spearman
  correlation, categorical pairs Cramer's V and mixed pairs the correlation
  ratio, by default bias-corrected so that many-level features do not look
  associated with everything. Features are clustered so redundant ones sit
  together, and ordered factors can be treated as numerical with
  `ordinalAsNumeric = TRUE`.

New helper:

* `flag_outliers()` flags values more than `nIQR` (default 2.5) interquartile
  ranges from the median, a rule that the outliers themselves hardly move.

Changes:

* `eda_plot_heatmap()` greys out cells with fewer than `minCount` rows
  (default 10), leaves them out of the color scale and counts them in the
  caption, so a median of a handful of rows no longer looks as reliable as
  the rest. Each tile shows its row count unless `showCounts = FALSE`. Use
  `minCount = 1` for the previous coloring.
* `eda_plot_scatter()` can highlight and label the points that most
  influence a linear fit: `nLabel` points per panel, picked by leverage or by
  Cook's distance (`labelBy`) above the usual `4 / n` cutoff, labelled with
  `feature_id` or the row number. In Ames, `Gr_Liv_Area` against
  `Sale_Price` picks out the three very large partial sales.

# nglib 1.1.0

* `theme_quant()` and `theme_poster()`, with `set_theme_quant()`,
  `set_theme_poster()` and `update_font_defaults()` to apply them to a whole
  session.
* Color and fill scales built on seven named palettes: `scale_color_quant()`,
  `scale_fill_quant()`, `scale_color_quant_manual()`,
  `scale_fill_quant_manual()` and their `scale_colour_*` aliases. An unknown
  palette name raises an error.
* Palette utilities: `get_palettes()`, `quant_pal()`, `plot_colors()`,
  `test_pal()` and `convert_mm_to_pts()`.
* EDA plots for univariate, bivariate and multivariate views of a data frame
  (`eda_plot_*()`), and the clustered correlation heat map
  `plot_correlations_gg()`.
  * Categories are ordered by the median of the numerical feature unless
    they are an ordered factor. Numeric or logical columns can also be used
    as categories.
  * `eda_plot_missing_values()` and `eda_plot_correlation_matrix()` use
    `theme_quant()` in the font of the current session theme, so they work on
    any graphics device.
  * `plot_correlations_gg()` uses only the numerical columns of a data frame,
    with pairwise-complete observations.
* Data helpers: `find_mode()`, `%notin%`, `change_na_to()`,
  `change_na_to_most_common_value()`, `median_by_grouping()`,
  `most_common_value_by_grouping()`, `significant_digits()`,
  `pct_diff_lagging()`, `pct_diff_leading()`, `nearest_multiple()` and
  `correlation_reorder_matrix()`.
