# rtemis.draw (development version)

* **Limits out of order stop in every chart.** `ylim` of a bar chart and of a boxplot, `value_limits` of a heatmap and a spectrogram, and `freq_range` and `time_range` of a `SpectrogramConfig` must increase, as `xlim` and `ylim` of the other charts must. The error names the two values. The axis was reversed, or the limits were left out.

* **One end of `xlim`, `ylim`, and `zlim` may be `NA` and follows the data:** `ylim = c(0, NA)` starts the axis at 0. The document of a config holds `[0, null]`. A stated end beyond the data stops with an error that names both. `value_limits` of a heatmap and a spectrogram takes two numbers.

* **A column name that is not in the data stops with an error that names its argument** in every config: `size`, `group`, or `color` of a `ScatterConfig` stopped with "`xlim` must be finite", and `group` of a `BarConfig` and a `LineConfig` was called `x`. A `TimeSeriesConfig` without `x` stops as well.

* **The schemas of the charts mark the members that name a column:** `x-rtemis.data_bound` is `"column_names"`, and `x-rtemis.required_to_draw` is `true` where the chart is drawn only with a column there.

* **`square = TRUE` takes categories as `x` of `draw_line()`.**

* **An argument of a fit outside its bounds stops with an error that names it:** `degree` below 1, `span` of 0 or less, or `k` below 3, which `mgcv` raised to 3 with a warning.

* **The confidence band of a fit ends at its bounds.** A thin streak ran from the first point of the band down to the x axis in `draw_scatter()` and `draw_line()` where the points of the curve are closer than a pixel.

* **A treemap begins below its title in large type.** The title ran into the tiles from a `title_font_size` of about 30.

* **The title of a map and of a network takes `title_font_size`, `title_font_weight`, and `title_color` of the theme**, in the widget and in an exported file. By default it has the size and the weight of the other charts' titles, 17 pixels and bold, where it had 14 pixels and a weight of 600.

* **A map takes the height below its title.** In a wide panel, the title stood over the northern regions.

* **A margin moves its own side alone.** With `margins = c(top = 60)` or `margin_top = 60L`, the other sides keep their defaults: 36 pixels, and 90 at the right of a spectrogram. They changed to 15% at the left, 10% at the right, and 80 pixels at the bottom. `square` and `equal_axes` take any of the four margins, where `draw_scatter()` asked for all of them.

* **A spectrogram with `show_colorbar = FALSE` takes the width of its color scale.** A column of 54 pixels stayed empty at its right.

* **`draw_graph()` draws a graph without node values by its weighted degree,** as `draw_network()` does, and takes a list of `edges` alone. Every node had half the size of `node_size`. Where no edge has a `sign` and a weight is negative, each edge takes the color of its weight's sign. In `draw_network()` with `nodes` that have a `value`, a node that only an edge names has none and the smallest size; it took its weighted degree beside the values of the others.

* **The labels of a network no longer overlap, and more of them show.** A label that would overlap another is hidden, those of the nodes with the most connections stay first, and zooming in shows more. The label of the node under the pointer always shows. The widget drew one label in each square of 100 pixels: labels overlapped in a dense network, and some were missing beside free space in a small one. An exported SVG file chooses its labels by the same rule, where it kept those of the largest nodes.

* **The title of a color scale stands half a line above the scale's first label.** With `legend_title`, the title touched the label at the end of a vertical bar.

* **The edges of a network have the width that `edge_scale` states, in pixels, in the widget too.** The widget drew them at half that width, 1.5 pixels for the default of 3, where an exported SVG file had 3.

# rtemis.draw 0.6.0

## Calls that now stop

These calls drew a wrong or an empty chart. Each stops with an error that names the column, the row, or the name at fault.

* **Text or a factor as `y` of a `BarConfig`.** Convert the column first: `as.numeric(y)`, or `as.numeric(as.character(y))` for a factor.

* **A factor as `value` of `draw_choropleth()` or as `weight` of `draw_network()`.** Convert it with `as.numeric(as.character(value))`; the chart drew the positions of the levels.

* **An infinite value in `value` of `draw_choropleth()`, or in a weight or `value` of `draw_network()`, `GraphEdge()`, or `GraphNode()`.** Set it to `NA`: `value[is.infinite(value)] <- NA`.

* **Dates as `y` of a line, scatter, or bar chart.** Give the dates as `x`, or draw a number, such as the days since the first date: `as.numeric(y - min(y))`.

* **Two series of one name in `draw_line()`, or two columns of one name in `draw_boxplot()`.** Name each once: `names(y) <- make.unique(names(y))`. The chart drew the first one's values for both.

* **Two nodes of one name in `draw_network()`,** in `nodes` or in the names of a matrix. Keep one row for each node: `nodes[!duplicated(nodes$id), , drop = FALSE]`; give a matrix unique names: `dimnames(x) <- rep(list(make.unique(rownames(x))), 2)`.

* **Two rows of one pair of nodes in `draw_network()` with different weights or signs.** Combine them first. In an undirected network, `b` to `a` is the pair of `a` to `b`: `ends <- edges[c("source", "target")]; edges[c("source", "target")] <- list(do.call(pmin, ends), do.call(pmax, ends)); edges <- aggregate(weight ~ source + target, edges, sum)`. The chart drew the first weight. `draw_graph()` shows the error in place of the chart. Rows of one weight and sign are one edge, which counts once in the `value` of its nodes. Two weights are one where they differ by at most 1e-9 of the largest weight, the rounding of a computed matrix; two different whole numbers always differ.

* **A matrix in `draw_network()` whose two triangles hold different weights for one pair of nodes,** unless `directed = TRUE`. Set `directed = TRUE`, or combine the two: `(x + t(x)) / 2`. The chart drew the upper triangle. An edge that the lower triangle alone holds is drawn.

* **A matrix in `draw_network()` whose rows and columns have different names,** such as the correlations between two sets of variables. Draw it with `draw_heatmap()`. The chart gave the columns the names of the rows.

* **Two times of a bar chart with `y` that read the same on the clock,** an hour apart at the end of daylight saving time. Draw them in UTC: `attr(x, "tzone") <- "UTC"`.

* **Two rows of one category and group in a `BarConfig`, of one x and group in `draw_line()` or a `LineConfig`, or of one region in `draw_choropleth()`.** Say how to combine them: `aggregate = "mean"`, `"median"`, or `"sum"`.

* **A missing, infinite, or negative value, or a cycle, in `draw_sankey()`.** Leave out the link, or reverse a negative one: swap its `source` and `target` and take `abs(value)`.

* **A task of `draw_gantt()` that ends before it starts.** Correct its times. A task that ends at its start is drawn.

* **A missing `label` or `group` in `draw_gantt()`, or a missing `source` or `target` in `draw_sankey()`.** Leave the row out, or name the category: `tasks$group[is.na(tasks$group)] <- "Unknown"`.

* **A value that is no color,** such as `palette = "Dark 3"` or `colormap = "Blues 3"`. Write the colors of a scheme: `colormap = hcl.colors(9, "Blues 3")`. A browser has no color for such a value. A `colormap` takes the names of eight schemes, such as `"viridis"`.

## Arguments with a new name

Each old name still works in this release, with a warning that states the new one. The next release removes the old names.

* `draw_heatmap()` and `setup_HeatmapConfig()` take `legend_orientation` for `colorbar_orient`. For `colorbar_orient = "horizontal"`, give `legend_orientation = "horizontal"` and `legend_position = "bottom"`, which draws the color scale below the cells.

* `draw_spectrogram()` and `setup_SpectrogramConfig()` take `reverse_colormap` for `colormap_reverse`, and `colormap = "theme"` for `colormap = "diverging"`.

* `draw_heatmap()`, `setup_HeatmapConfig()`, `draw_spectrogram()`, and `setup_SpectrogramConfig()` take `value_limits` for `zlim`, the limits of the color scale. `zlim` of `draw_scatter3d()` stays: it sets the limits of the z axis.

* `draw_sankey()` and `setup_SankeyConfig()` take `orientation` for `orient`.

* `theme_light()` and `theme_dark()` take `palette` for `color`.

* `dist_method` and `hclust_method` of `draw_heatmap()` and `setup_HeatmapConfig()` take the full names of the methods of `dist()` and `hclust()`: `"manhattan"` for `"man"`, and `"ward.D"` for `"ward"`.

## Changes

* The text of a chart is 14 pixels by default, and the title 17; it was 12 and 14. `theme_light(base_font_size = 12)` draws the earlier sizes. The labels of `draw_sankey()` and the cells of `draw_confusion()` are 14 pixels as well, by `label_font_size` and `font_size`.

* `legend_position` is `"top-right"` by default, so that a title at the left and the legend share one line; it was `"top"`, centered. The color and size keys of `draw_scatter()` stand at the right of the plot. A map's legend stays at the bottom right, and the color scale of a heatmap or a spectrogram at the right.

* `node_color` of `draw_graph()` and `draw_network()` is `NULL` by default, which takes the first color of `palette` or of the theme. A network without communities ignored a `palette` and drew its nodes in teal.

* `setup_TimeSeriesConfig()` draws the rolling mean by default, as `draw_ts()` does; `roll_fn = "none"` draws the observations alone. `draw_xt()` has the argument `roll_fn`, `"none"` by default, and draws what it drew.

* `resolve()` leaves an unset `xlab`, `ylab`, or `y2lab` of a bar, line, scatter, time series, histogram, or density chart `NULL`, and a document of the config states no name. The chart draws the name that `resolve()` filled in. `y2lab = ""` draws no name of the right axis.

* The y-axis of `draw_scatter()`, `draw_fit()`, and `draw_line()` with `fit` takes in the fitted curves and their bands, which were cut at the range of the points. A band that would take more than half of the axis beyond the points, such as that of a loess fit of few points, is still cut. `ylim` sets the axis as before. `resolve()` leaves unset limits of a scatter or line chart with `fit` `NULL`.

* The labels of `draw_manhattan()` stand at the axis; they stood about 45 pixels below it.

* The numbers of `draw_confusion()` and the names, counts, and correlations of `draw_pairs()` stand in their cells from the first draw. They faded in within a second, and those of `draw_confusion()` again after every resize.

* The tooltip of a scatter chart whose `xlab` or `ylab` is `""` names the value by its column; it wrote no name.

* The labels of the comparisons in `draw_boxplot()` and of the zeitgeber times in `draw_ts()` follow the text size of the theme.

* Every chart with `legend_position` gains `legend_orientation`: `"vertical"` stacks the entries of a legend in one column, also above or below the plot, and `"horizontal"` sets them in rows, also beside it. It sets the direction of a heatmap's or a spectrogram's color scale as well.

* Every chart with axes but the heatmaps gains `show_x_grid` and `show_y_grid`, and `draw_scatter3d()` `show_z_grid` as well, which draw or hide the gridlines at the ticks of one axis. `NULL` follows the type of the axis: drawn for numbers, and not for categories or times.

* `draw_density()`, `draw_histogram()`, `draw_ts()`, `draw_xt()`, and `draw_scatter3d()` take `xlim` and `ylim`, and `draw_scatter3d()` `zlim`. The time series functions and `draw_survival()` take the margins `margin_top`, `margin_right`, `margin_bottom`, and `margin_left`.

* `draw_scatter3d()` gains `fit_per_group`, as in `draw_scatter()`: `FALSE` fits one surface over every group, drawn in gray under its own legend entry. The documentation of `fit` names `"polynomial"` and `"loess"`, which draw a surface as well.

* `colormap` of `draw_heatmap()` and of `draw_scatter()` takes the name of a scheme, as in `draw_spectrogram()`: `"magma"`, `"inferno"`, `"plasma"`, `"viridis"`, `"cividis"`, `"rocket"`, `"mako"`, or `"turbo"`. Both gain `reverse_colormap`.

* The labels of the categories under bars, boxes, or a line are turned by 90 degrees where they do not all fit side by side, so every one is drawn down to 14 pixels a category; below that, labels are left out at even steps. `category_label_angle = 45` turns them by 45 degrees, down to 20 pixels. A bar or a line chart left out labels, and those of a box plot ran over each other. See "Category labels" in `?draw_bar`.

* `fit = "gam"` fits a cubic regression spline of basis dimension 10 whose smoothness REML selects, `mgcv::gam(y ~ s(x, bs = "cr", k = 10), method = "REML")`, in place of a thin plate spline selected by GCV; surfaces of `draw_scatter3d()` take the same. `fit_params = list(bs = "tp", method = "GCV.Cp")` gives the earlier curve.

* The band around a fit is the pointwise 95% confidence interval of its mean. Its bounds are computed on the scale of the link, so the band of a binomial fit stays within 0 and 1, and with the quantile of the t distribution where the dispersion is estimated: at 10 points the band of a line is 18% wider. `se_times` is unset by default, in place of 1.96; a number sets the multiple of the standard error as before.

* A fit needs at least 3 rows, also without a band. One group of several without enough rows, or with too few distinct `x` values for a GAM, keeps its points without a curve, and a message names it; the whole call stopped.

* A loess fit has a band up to 10,000 rows, counted for each fit. Above that its curve stands alone, and a message names the groups; `fit = "gam"` has a band at that size. At 50,000 rows the call stopped after 20 seconds.

* The legend states an R-squared for a Gaussian fit and an rtemis learner alone; a binomial or a Poisson fit states none.

* `draw_boxplot()` draws the outliers of each box, and so does `draw_violin(show_box = TRUE)`; `boxpoints = "none"` leaves them out. A chart draws at most 10,000 points: above that the boxes stand alone, with a message, and `boxpoints = "all"` stops.

* Violins trace their density at 512 points in place of 128.

* `draw_survfit(risk_table = TRUE)` counts at most 6 round times, such as 0, 200, 400, 600, 800, and 1,000 days, in place of 5 at equal distances, such as 255.5 days.

* An infinite value of a line, bar, scatter, box, violin, histogram, or density chart, or of `draw_fit()`, counts as a missing one, and a message gives the number. Most of these calls stopped.

* A message gives the number of breaks in the lines of a chart, where a value between two points is missing.

* `draw_histogram()` puts a value that equals an edge into the bin above it, so ages of 20 to 29 are one bin, with every setting of the bins. Where the largest value stands on the last edge, one more bin begins there; the last of the edges that `bin_edges` gives belongs to the last bin. Counts of values on an edge, such as whole numbers, differ from those of an earlier version and of `hist()`; `hist(x, right = FALSE)` counts in this way.

* `bins` of `draw_histogram()`, or a single number as `breaks`, is the most bins, from 2; it was a suggestion that the chart could exceed. A call that sets it can draw fewer bins: for values from 0 to 10, `bins = 8` draws 6 bins of width 2 in place of 10 of width 1.

* `draw_histogram()` without `breaks` takes bins of a round width, 1, 2, or 5 times a power of ten, at most 20 of them, and of whole width for integers. `breaks = "Sturges"` gives the rule of an earlier version.

* The tick labels of a histogram stand on the edges of its bins, where bins of width 2 had labels at 5 and 15. Bins of unequal width and bins around whole numbers, such as 0.5 to 1.5, keep round labels.

* Scatter, pairs, significance, survival, heatmap, spectrogram, and boxplot charts draw up to 10,000 points, cells, or marks of a series in one step, and longer series in data order in steps of a quarter of the longest, up to 50,000, so a chart of many points appears sooner.

* Charts of thousands of groups are built in milliseconds: 2,000 groups of 25 rows took a line or a scatter chart 1 second and a bar chart 4 seconds or more.

* A drawing lays out its legend, axes, and color scale before it draws its series and paints, so a chart of 100,000 points in groups appears in about half the time.

* The tooltips of `draw_spectrogram()` and `draw_scatter3d()` write axis titles, column names, and group names as text, so HTML in a name is shown and never run.

* Data that a line, scatter, bar, box, pie, funnel, treemap, sunburst, radar, Sankey, Gantt, heatmap, or time series chart cannot draw stops the call, with an error that names the argument, the column, and the row: two rows of one x in a line, a negative share of a pie, links that form a cycle, `xlim` or `equal_axes` with categories, `row_cut` without a tree. The call returned, and the chart showed the reason in its place, so a script or a report went on.

* Every color name of R is drawn, such as `"steelblue4"`, which a browser does not know. `draw_spectrogram()` and a heatmap over a theme mix color names and `rgb()` text, and a box of such a color has a translucent fill; the first two stopped, and the box was filled opaque. "gray" (in both spellings), "green", "maroon", and "purple" are drawn with their CSS colors, as before; see `?Theme`.

* A chart whose data cannot be drawn shows the reason in its place, and the later charts of the page are drawn. A chart or a figure of `draw_panels()` in a hidden tab or a collapsed section is drawn when it is shown; a heatmap, a confusion matrix, or a figure there stopped the page.

* Stacked lines whose series hold different x values drew each value on the value of the same position in the series below; `draw_line(stack = TRUE)` draws it on the value at the same x. A point where a line below has no value has no place on the stack; it is left out, and a message gives the number of such points.

* Scatter charts with `size` or `color`, histograms, density charts, and time series of more than about 120,000 values drew nothing and stopped with an error; they draw every value.

* `draw_choropleth(classification = "jenks")` drew a region alone at the highest value in the class below it; it draws the region in a class of its own. With the default `"quantile"`, a highest value that several regions share has a class of its own where a quantile falls on it. Both leave out classes without a region and spread the colors over the classes that remain, so the highest class has the darkest color and the colors between can differ from those of an earlier version.

* `draw_spectrogram()` of a matrix whose frequencies fall, such as a wavelet transform, drew high frequencies at the bottom; it draws frequencies and times from low to high in any order of the rows and columns.

* Charts drew `integer64` values, which `data.table::fread()` and database drivers return, as numbers near zero; they draw the integers, with a message where one is beyond 2^53 and has 15 significant digits.

* `draw_line()`, `draw_bar()`, and `draw_xt()` with a series named `.x`, `.category`, or another name of an internal column drew the wrong values or no series; they draw a series of any name.

* `draw_xt()` with dates for one series and date-times for another drew each date-time at the start of its day; it draws date-times at their time and dates at midnight.

* `draw_ts()`, `draw_xt()`, and `draw_line()` prepare date-times about 60 times faster: 300,000 of them take 0.06 s in place of 4 s.

* The labels of a date axis overlapped in a narrow chart; the axis takes the ticks that its width holds, such as each quarter with the year.

* The labels of a numeric axis touched in a narrow or a short chart; the axis takes fewer ticks there.

* The plot of a chart begins 12 pixels below its title and a legend at the top, which share one line where they fit and stand one below the other where they meet. The title lay over the top of some plots, and a legend always took a row of its own. A legend at the bottom stands 12 pixels below the axis title. The top margin of `margins`, where set, stays, and the title stands right above the plot.

* `margins` of the `draw_*()` functions is `NULL` by default, as the margins of a config are. A chart without margins takes narrower side margins below 600 pixels, 8 pixels in place of 36 at 300 pixels and below. Below a height of 300 pixels it takes narrower margins above and below, 8 pixels at 150 pixels and below, and keeps the margin under a title.

* The steps of a survival curve, its confidence band, and a precision-recall curve were slanted in a narrow chart; each is horizontal or vertical at every width.

* The labels of the medians and of the landmarks in `draw_survival()` and `draw_survfit()` lay over the curves and over each other; each moves to a free place beside its line or its point, or to the one that covers least where the chart is narrow.

* A square scatter chart with `color` or `size` drew the labels of its horizontal axis outside the chart.

* `draw_scatter()` with `color`, `size`, and `legend_position = "top"` or `"bottom"` cut off the keys at the edges of a narrow chart; the size key stands below the color scale where a row of both is too wide.

* `draw_spectrogram()` of a signal places each window at the time of its center, with the first sample at 0 seconds; it placed a window at its start, so an event appeared about half a window early. It draws the last whole window, which it left out for some lengths of the signal.

* `aggregate = "sum"` of a `BarConfig`, a `LineConfig`, or `draw_line()` drew 0 where every value is missing; it draws nothing there, as `"mean"` and `"median"` do.

* `draw_spectrogram(db = TRUE)` of a signal in a small unit, such as volts of an EEG, drew its quieter parts at one level about 13 dB below the peak; it draws the full `db_range` in any unit.

* Charts with a column named `toString`, `valueOf`, or another member of a JavaScript object stopped in the browser; they draw it as any other column.

* A vertical Sankey diagram broke the words of a label over a node narrower than them, such as "Withdrew" over three lines; the gap between its nodes grows until the words fit, up to half of the diagram's width. A label over a wide node broke before its last letter, as in "Screene" and "d", in the font of the theme.

* A class name of a confusion matrix, or a label of a vertical Sankey diagram, broke within a word where it held a letter outside ASCII, such as "ü", or where the browser measured fonts slowly.

* The title of `draw_network()` and `draw_graph()` crossed the nodes at the top of the network. The network starts below its title, also in an exported SVG file.

* The web of `draw_radar()` shrinks where the name of an indicator would run into the title or the legend, or over the edge of a small chart.

* A chart over dates labels its first or last date where it falls on a tick, such as "May" at May 1; the label was missing.

* The name of the z axis of `draw_scatter3d()` wraps in the room beside the cube, where its beginning was cut off.

* A row with a missing category drew a bar, a Sankey node, or a radar series named "null", counted with the text "NA" where the data held it. Bar and radar charts leave such a row out, as line charts and scatterplots do. For bar, radar, line, and scatter charts, for `draw_scatter3d()`, and for `draw_fit()`, a message gives the number of rows and the column without a value.

* Charts of a column made by `scale()`, a matrix of one column, drew axes without a line or bars; they draw its values.

* `draw_network()` prepares a network of 300 nodes and 44,850 edges in 0.4 s in place of 17 s.

* `draw_network()`, `draw_graph()`, and `NetworkConfig` with `color_by_group = TRUE` drew communities in the package's colors under any theme; they take the theme's palette where `palette` is not given.

* `draw_network()` of an edge list with negative weights and no `sign` column drew every edge in gray and grouped nodes of a negative edge together; it draws the edges in the colors of their signs, as it does for a matrix.

* `draw_roc()`, `draw_pr()`, `ROCConfig`, and `PRConfig` with a factor `split` or class column drew the curves in the order of the rows; they draw and color them in the order of the levels.

* The reset button of the toolbox moved the plot under the toolbox and the legend under the axis; the chart keeps its layout. In Shiny, an output that is replaced or removed releases its chart.

* `draw_line()` of zeros, or of one point at zero, stopped with an error about `ylim` or `xlim`; it draws them on an axis with room around zero.

* `fit = "polynomial"` stopped where x holds large values, such as calendar years, and any `fit` stopped for groups of numbers from 100,000; both are fitted.

* `draw_calibration()` draws a million rows in about a second; it drew nothing within 20 seconds.

* `draw_roc()` and `draw_pr()` draw a million rows in about 3 seconds; `draw_roc()` took about 20. The line runs through every vertex; above 10,000 vertices, the hover shows one of the vertices that share a place, with its exact values.

* `draw_ts(roll_fn = "median")` computes a window of 1,001 on 20,000 values in 6 ms in place of 2.8 s.

* `draw_heatmap()` of a matrix of zeros drew the middle of the negative color; it draws the background, the color of zero.

* `draw_gantt()` drew tasks with dates on an axis of numbers from 1970 unless `axis_type = "time"` was set; it draws them on a time axis.

* Line, scatter, and bar charts of a config whose `y` holds durations or logical values drew nothing; they draw them as numbers.

* `show_risk_names = TRUE` in `draw_survival()`, `draw_survfit()`, and `SurvivalConfig` writes the name of each group at the left of its row of the risk table, for which the left margin widens up to 30% of the chart's width. By default the color of a row names its group and the margin keeps its width.

* `caption`, an argument of the functions that draw line, bar, scatter, box, violin, histogram, density, heatmap, spectrogram, survival, ROC, precision-recall, calibration, volcano, and Manhattan charts, and of their configs, draws a text below the plot, such as the method of a fit or the source of the data.

* `draw_heatmap()` takes `xlab` and `ylab`, the names of the axes of its columns and its rows.

* `draw_heatmap()` keeps margins as deep as its labels are, so a chart 300 pixels wide has room for its cells. Column labels that do not fit side by side are turned by 90 degrees, or by 45 with `category_label_angle = 45`, as those of a bar chart are; they were turned by 45 degrees where one had more than four letters. `show_values` prints no value where the widest one does not fit its cell, where the values ran over each other.

* A map of the United States fills its panel, up to 8 pixels at the edges: the contiguous states took about 490 pixels of a panel of any size, and a panel narrower than about 520 pixels cut their coasts. A map of the world is fitted to a panel narrower than 675 pixels, which cut it. A panel that changes size fits the map again, until the reader moves it. A message names the states and territories outside the 48 contiguous states that have values, since the map opens without them.

* The legend of a map stands in a row above or below the map where it would cover a region in its corner, as it covered Florida in a panel narrower than about 560 pixels. A legend in a corner at the top stands under the title. Its bounds separate thousands with a comma, as the axes of other charts do. A map of the United States draws a territory, such as Puerto Rico, where it has a value.

* `show_insets = TRUE` of `draw_choropleth()`, `draw_map()`, and `setup_ChoroplethConfig()` draws Alaska and Hawaii as insets below the other states of a map of the United States, in the browser and in an exported file. Each stands in a frame with its name: Hawaii at the scale of the map, and Alaska at half of it, which its frame states. By default each stands at its own place, outside the view on which the map opens.

* The axis of a survival chart labels every probability with two decimals: 0.00, 0.20, up to 1.00. The labels were 0, 0.2, and 1.

* The risk table of a survival chart takes the font of the theme. It was drawn in the browser's sans-serif font.

* The labels of the medians and the landmarks of a survival chart have an outline in the color of the background, so they are legible where a curve crosses them.

* The title of every chart stands at the top left, where it begins at the left edge of the plotting area, such as the y axis or the first cells of a heatmap. `title_position = "center"` or `"right"` of `theme_light()`, `theme_dark()`, and `Theme()` centers it on the plotting area or ends it at the right edge. `title_align_to = "chart"` aligns it with everything that the chart draws, from the name of the y axis to a legend beside the plot. A title wider than the plotting area moves outward to the edge of the chart. A title over a map, a network, a diagram, or a 3D scatter plot stands at the edge of the whole chart. Most charts centered their title, and that of a heatmap stood at the left edge of the cells.

* `title_coordinates` and `legend_coordinates` of `theme_light()`, `theme_dark()`, and `Theme()` place the title and the legend anywhere on a chart. Each takes two numbers from 0 to 1, from the left and from the bottom: `theme_light(legend_coordinates = c(1, 0))` puts the legend in the bottom right corner. The title and the legend stay within the chart at every size and take no room from the plot. A color scale, or the keys of a scatter plot without a legend, moves in the same way.

* The title of a 3D scatter plot in an exported SVG file follows `title_position` and the font settings of the theme, as the title in the browser does.

* A color scale at the top or the bottom of a narrow chart stays within the chart, its title included. Its right end was cut off.

* `draw_heatmap()` fills the cell of a missing value with gray and shows "NA" when the pointer is over it. The cell was blank, as a cell of 0 is on the default color scale. The cells that `triangle` leaves out stay blank.

* `draw_heatmap()` writes whole numbers, such as counts, without decimals: "12" in place of "12.00", in the cells, the tooltip, and the color scale. Other values keep two decimals, and `value_digits` sets the number.

* `theme_light()` draws subtitles and captions in a gray lighter than the axis text, as `theme_dark()` does; `subtitle_color` sets another color.

* `draw_scatter()` takes dates and date-times for `x`, as `draw_line()` does.

* Errors name the cause and the row or column for a line over the end of daylight saving time, a clustering without a distance between two rows, a map row without a location, and `y` without a value. `draw_histogram()` draws one value with `breaks = "Scott"` or `"FD"`.

* `draw_network()` keeps an edge whose weight equals `threshold` but for rounding, and counts a self-loop of an edge list once in the `value` of its node, as it does for a matrix.

* Maps ship MapLibre GL JS 5.24.2, which corrects a flaw in its cleaning of attribution text (`GHSA-jrc7-96c5-q579`). The maps of this package show no attribution text, so none was exposed.

* Whole numbers of 16 digits, such as IDs and times in microseconds, lost their last digit; charts draw, name, and group by every whole number up to 2^53. A number that names a category, a node, or a group is written in full, so 1e5 is "100000", where it was "1e+05". Other numbers have 15 significant digits, so 0.3 and `0.1 + 0.2` are one x and one group.

* `draw_heatmap()`, `draw_volcano()`, `draw_manhattan()`, `draw_survival()`, `draw_survfit()`, and `draw_boxplot()` with observation points prepare large data 7 to 60 times faster: a heatmap of 500 by 500 cells takes 0.6 s in place of 20 s.

* `draw_scatter()` reads a one-column data frame `x` or `y`, including a data.table or a tibble, as its column, and takes the column name as the default axis title; `true_pred_data()` and `draw_fit()` read a one-column data frame as one variable.

* `read_chart_config()` reads each value by the type its chart's schema declares: an integer property takes a whole number, and a property the chart does not have is an error. `write_chart_config()` writes each double in the shortest form that reads back identical, so `0.1` is written `0.1`.

* The `setup_*Config()` functions, and the `draw_*()` functions that call them, accept a whole-number double, such as `5`, for an integer argument.

* Charts and A3 diagrams are built by the TypeScript package `@rtemis/draw`, which rtemislive also uses. `compile()` on every chart config other than `NetworkConfig`, `ChoroplethConfig`, and `MermaidConfig` returns a `BuildRequest`, which holds the chart type, the data as JSON, the config, and the appearance. The widget builds the option in the browser, and `save_drawing()` builds it in Node.js. `echarts_option()` returns the ECharts option a drawing renders. The network and choropleth widgets and their SVG export lay out, classify, and style the data with `@rtemis/draw` functions.

* A legend placed by `legend_position` aligns with the plot area as drawn, after the value axes' end labels are set, and a legend in a narrow panel keeps each name on one line.

* `Theme`, `theme_light()`, and `theme_dark()` gain `legend_item_gap`, the gap between legend items in em of the legend text size, and `a3`, an `A3Theme` of the A3 annotation palettes and colors; an A3 diagram takes its colors from the theme unless its config sets them, and its legend, title, and fonts from the theme's general tokens.

* Charts write no theme-owned styling: the ROC, precision-recall, calibration, and survival legends take the theme's text size and ECharts' item gap; 3D axes take the theme's text and axis colors; reference lines, chance diagonals, boxplot brackets, and axis pointers take the theme's `neutral_color`. `ROCConfig` and `CalibrationConfig` `diagonal_color` default to `NULL`, the neutral color.

* A complete chart record (`write_chart_config(complete = TRUE)`) states the theme it was drawn with in a `theme` member, and `read_chart_config()` restores it, so `draw()` of the config draws with that theme unless the caller passes one. The automatic light/dark theme is recorded as the light theme and reads back as automatic. `Theme` gains `origin` and `writer`, and the theme is published as `theme/v1` with a record form.

* `theme_light()` and `theme_dark()` set `axis_label_gap` to 2/3 em, `axis_name_gap` to 0.625 em, and `axis_name_location` to `"middle"`: tick labels stay 8 pixels from the plot at the default 12-pixel text, and axis names sit 7.5 pixels clear of the tick labels.

* `Theme` holds the tokens of a theme, which every backend reads: `scheme`, `font_family`, the text sizes, `font_weight`, `title_font_weight`, `palette`, `bg_color`, `fg_color`, the component colors, `grid_opacity`, `grid_style`, the sign colors, `axis_label_gap`, `axis_name_gap`, `axis_name_location`, `show_axis_lines`, and `colorbar_font_size`, plus `echarts`, an ECharts theme patch. The `Theme()` arguments `color`, `background_color`, `text_style`, `title`, `legend`, `tooltip`, `data_zoom`, `line`, `radar`, `bar`, `pie`, `scatter`, and the four axis types are deprecated: `color` sets `palette`, `background_color` sets `bg_color`, and the others set keys of `echarts`, with a warning. Reading a removed property, such as `theme@background_color`, is an error; `theme@bg_color` holds the background. A list `theme` is deprecated. `to_list()` on a `Theme` returns the token document. `theme_light()` and `theme_dark()` gain the new tokens and `echarts`.

* `draw_pairs()` and `PairsConfig` draw every pair of the numeric and categorical columns of a data frame or matrix in one grid: scatterplots, boxplots, and count tables below the diagonal; densities and frequency bars on it; and associations above it (correlations by `cor_method`, the correlation ratio η, and Cramér's V), or the lower cells mirrored (`upper_panel = "mirror"`). An optional `group` colors the points, densities, and per-group correlations.

* `draw_treemap()`, `draw_sunburst()`, `draw_radar()`, and `draw_funnel()` draw treemaps, sunburst charts, radar charts, and funnel charts, with the configurations `TreemapConfig`, `SunburstConfig`, `RadarConfig`, and `FunnelConfig`.

* `fit` takes `"polynomial"` (`fit_params` `degree`) and `"loess"` (`span`) besides `"glm"`, `"gam"`, and rtemis learners; `fit_per_group = FALSE` fits one curve over every group.

* `draw_line()` and `LineConfig` gain `aggregate` (`"none"`, `"sum"`, `"mean"`, `"median"`), which combines the rows that share an x and group, `stack`, which stacks filled areas and requires `area = TRUE`, and `line_style`, the dash pattern of each line. `group` combines with several `y` columns. `points` defaults to `FALSE`, and a value with no neighbor to join keeps its marker. `draw_line()` takes `zoom` as `TRUE` or `FALSE` and `margins` in pixels.

* `draw_line()` and `LineConfig` take the fit arguments of `draw_scatter()` and draw each fit dashed in its line's color, with `aggregate = "none"` and `area = FALSE`.

* `draw_scatter()` gains `color`, `color_scale_type`, `colormap`, and `color_title`, a continuous color scale for one `y` column, and `point_size`; `size` sets each symbol's area in proportion to its value, the largest at five times `point_size` across, and adds a size key titled by `size_title`. The color scale and the size key sit beside the plot on the side `legend_position` names, or opposite a categorical legend; with a color scale, fits are gray. `ScatterConfig` `y` takes several columns.

* Fit legend entries write R-squared as `R²`.

* `xlab` and `ylab` accept `""`, which draws no axis name, in `draw_scatter()`, `draw_line()`, `draw_bar()`, `draw_boxplot()`, `draw_histogram()`, `draw_density()`, and their configs, `TimeSeriesConfig` included; `NULL` derives the label from the data.

* `draw_add_fit()` accepts named coordinate and bound vectors, such as the columns of a `predict(..., interval = "confidence")` matrix, and drops their names.

* `BarConfig` gains `group`, which splits each value column into one series per group, `aggregate` (`"none"`, `"sum"`, `"mean"`, `"median"`), which combines the rows that share a category and group, and `ylim`, the value axis limits. A `BarConfig` with `y` unset counts the rows of each category and group. A factor group or category keeps its level order, and a horizontal bar chart lists its categories top to bottom. `draw_bar()` takes `zoom` as `TRUE` or `FALSE` and `margins` in pixels.

* `draw_histogram()` takes `zoom` as `TRUE` or `FALSE` and `margins` in pixels. The y axis is named after a bar's height unless `ylab` is given: the normalization ("Count", "Percent", ...) or the bin statistic of the column ("Mean X").

* In `draw_survival()`, `draw_survfit()`, and `SurvivalConfig`, `show_median` defaults to `TRUE` and labels the median; landmarks read as percents; the risk table draws one row per group in its color under a time axis that labels the risk times; one ungrouped curve draws no legend.

* With `height` unset, a Gantt chart takes 20 pixels per task row plus 96, at least 220, and every row is labeled.

* Sankey links default to a source-to-target gradient (`link_color = "gradient"`, `link_opacity = 0.2`) and highlight a node's links on hover; rows with the same source and target are summed. `SankeyConfig` gains `link_color`, `link_opacity`, `label_font_size`, and the four `margin_*` members.

* In `draw_ts()` and `draw_xt()`, shading from `shade_bin` spans each run's first and last observation. `TimeSeriesConfig` gains `min_obs`, the fewest values present a rolling window needs for a summary: by default a majority of the window, and the complete window for `"sum"`.

* `compile()` on a `HeatmapConfig` validates the matrix, masks the triangle, and clusters in R; the color scale derived from the theme follows the light or dark scheme the widget draws in.

* `draw_choropleth()`, `draw_map()`, `MapLibreOption`, and `ChoroplethConfig` gain `aggregate` (`"none"`, `"sum"`, `"mean"`, `"median"`), which combines the rows naming one region. The classes cover the values of the regions the rows name; legend bounds take three significant digits.

* A network node outside the hovered node's neighborhood keeps its own color at 30% opacity.

* `draw_network()`, `draw_graph()`, `SigmaOption`, and `NetworkConfig` gain `seed`, which sets community detection, the force layout's random starting positions, and the random layout.

* Pie values that share a label sum into one slice. `PieConfig` gains `inner_radius` and `show_labels`; `draw_pie()` gains `show_labels`, and its two-element `radius` sets the inner and outer radius.

* `draw_add_surface(expand = FALSE)` on a 3D scatter stops when the chart is built if the surface lies outside the axes. The spectrogram's `margins` take pixels, `SpectrogramConfig`'s `overlap` is a fraction of `n_fft`, and its tooltip names each value after its axis. The calibration chart's title is centered. viridisLite is removed from Imports. The 3D scatter's axes take nice limits and ticks labeled at the interval's decimals.

* `draw_fit()` names the x axis "Observed" by default.

* `draw_boxplot()`, `draw_violin()`, and `BoxplotConfig` gain `group_layout`, which places the group levels on the category axis or in the legend, `color_by_group`, `ylim`, and `mean_marker`, a diamond at each box's mean, which `draw_varimp(type = "boxplot")` sets. A one-series boxplot draws its boxes in one color unless `color_by_group = TRUE`, and a horizontal boxplot lists its categories top to bottom. `draw_boxplot()` takes `zoom` as `TRUE` or `FALSE`.

* In `draw_volcano()`, `draw_manhattan()`, and `draw_pvals()`, the middle group reads "Not significant", a significant estimate equal to `x_thresh` is positive, the y axis reads "-log10(Holm-adjusted p)", hover shows the estimate and p-values to three significant digits, and a Manhattan plot of more than 40 outcomes leaves the outcome axis unlabeled.

* In `draw_roc()` and `draw_pr()`, a legend title, on its own row above the entries, names the measure ("AUC", or per resample "AUC: mean (SD)"), and each entry names the split, or the class for a multiclass chart, and its value: "Test 0.85", or "Test 0.77 (0.07)" per resample. `digits` defaults to 2, and values are written as `rtemis.core::ddSci()` writes them, so a nonzero SD below 0.005 reads "4e-04".

* The confusion matrix's `correct_color` and `incorrect_color` default to the theme's negative (blue) and positive (orange) sign colors.

* The density chart's y axis is named "Density" unless `ylab` is given. `draw_density()` takes `zoom` as `TRUE` or `FALSE` and `margins` in pixels.

* The A3 widget rebuilds the diagram when the viewer switches between light and dark. Its tooltip groups annotations under family headings, as in rtemislive.

* `A3Config` requires `n_per_row` of at least 2 and a positive `residue_spacing`, the values the layout accepts.

* `draw_panels()` accepts A3 drawings.

* `A3Config` and `draw_a3()` take `annotation_gap` and `position_label_gap`, the pixel gaps to processing overlays and position labels; `A3Config` accepts `position_every = NULL` for no position labels, and the `chart/a3/v1` schema lists the three `ptm_placement` values.

* `draw_a3()` labels each variant in the residue tooltip as `<from><position><to>`, or `<from><position>del` for a deletion, once per distinct change, with the sources of every record that carries it (`P301L (ClinVar, UniProtKB)`).

* The package ships `power_generation`, `satisfaction_survey`, and `symptom_scores`, synthetic datasets used by the examples.

* `draw_a3()` and `draw_protein()` accept the annotations of rtemis.a3 0.6.1 and of 0.7.0, whose position and range indices are integer vectors and matrices and whose variants are named lists.

* `draw_panels()`, `draw_confusion()`, `draw_roc()`, and `draw_pr()` follow the width of the viewer or browser window with `width` unset, as other charts do; `draw_panels()`, `draw_roc()`, and `draw_pr()` also fill its height. `save_drawing()` keeps their default pixel sizes.

* A chart with `height` set and `width` unset spans its container. Square and equal-axis charts and square-cell heatmaps fit within a filled window, and a numeric `width` sizes the canvas to that width.

* `draw_pr()` draws precision-recall curves from labels and probabilities or from curve records (pooled, or one curve per resample) as step functions whose area is the average precision, with a prevalence baseline per curve group; `PRConfig`, `setup_PRConfig()`, and the `pr` chart schema describe the chart, and `pr_vertices()` computes its records.

* `draw_roc()` curves start at the first color of the theme palette, as `draw_pr()` curves do, so the two charts color the same groups alike; the chance line keeps `diagonal_color`.

* Grouped charts order a factor `group` by its levels, in series, colors, and legends, and drop levels without drawn rows; other vectors keep first-appearance order. `true_pred_data()` returns a factor `group` as a factor `sample`.

# rtemis.draw 0.5.4

* `draw_mermaid()` renders Mermaid diagram text with 'Pele' as a scrolling SVG widget that follows the light or dark theme and the palette, highlights selected nodes with `node_color` and `fill_alpha`, and exports it to SVG; `MermaidConfig` and `setup_MermaidConfig()` describe a diagram for `draw()` and the chart schemas, reading `.mmd` files through `dat_path`.

* Compatible with S7 releases after 0.2.2. `FitLayer()` and `SurfaceLayer()` declare their coordinate defaults as quoted expressions, which requires rtemis.core 0.4.7 or later. Load, unload, and build hooks use `S7_on_load()`, `S7_on_unload()`, and `S7_on_build()` when S7 provides them, with `methods_register()` for earlier S7 releases. The minimum S7 version is unchanged.

* `draw_harmonograph()` draws harmonograph curves from random or supplied pendulum frequencies, damping rates and phases.

* `draw_scatter3d()` uses perspective projection by default, with configurable camera distance and an orthographic option; SVG export follows the configured camera.

* 3D hover guides use dotted lines and follow the active theme with their value labels, preserving explicit color settings.

* The `rtemis.font_family` option sets the font of every visualization, e.g. `options(rtemis.font_family = "Geist")`; `theme_light()` and `theme_dark()` follow a font family with the system UI font as the fallback. SVG export of diagrams measures labels in the theme font when it is installed and 'systemfonts' is available.

* `Theme`, `theme_light()` and `theme_dark()` gain `negative_color`, `neutral_color` and `positive_color`, used by every chart that colors by sign unless the chart sets its own colors.
* `compile()` gains `theme`, so colors computed before drawing follow the theme the chart will be drawn with; `draw()` passes its theme.
* Significance plots, network edges, and heatmap and spectrogram scales share one colorblind-safe sign pair by default: blue for negative, orange for positive, gray for neither.
* Heatmap and spectrogram color scales fade to the theme's background, including a custom theme's.
* Histograms gain `border_alpha` for a solid bar outline (default 1); unset `fill_alpha` is 0.5 where overlaid groups overlap and 0.75 otherwise.
* Volcano plot annotations are placed clear of each other and of annotated points, in the browser and in SVG export; the significance threshold label sits outside the plotting area.
* `summarize_varimp()` returns the per-variable summary across folds and the ranking that `draw_varimp()` draws.
* `draw_varimp()` treats an omitted variable row as an unavailable score; the `absent` argument is removed, and a producer supplies zero scores explicitly.
* `draw_scatter()`, `draw_bar()`, `draw_histogram()`, `draw_density()`, `draw_boxplot()`, `draw_volcano()`, and `draw_manhattan()` gain `zoom`, as do their chart configurations: a slider with drag panning on the x-axis (the category axis for bars and boxplots), or box-zoom, undo, and reset controls with drag panning on both axes for scatter and volcano plots. Square and equal-axes scatter plots zoom both axes together and omit box zoom.
* Mouse-wheel zoom requires the Shift key in every chart, including `draw_line()`, `draw_ts()`, and `draw_gantt()`; the plain wheel and a one-finger touch drag scroll the page, and two-finger pinch zooms.
* `draw_a3()` takes `zoom`; `enable_zoom` is deprecated and sets `zoom` with a warning.
* Histograms update without transition, so hovering a bar during a legend toggle or zoom leaves the y-axis at the correct scale; `EChartsOption` gains `animation_duration_update`.
* Value axes label their ends only where they fall on a tick, in every chart and after zoom, so axes show rounded labels, such as 2 to 12, rather than 1.8 or 11.47; line, scatter, boxplot, and volcano axes label tick-valued ends.
* SVG export omits zoom sliders and toolbox buttons and returns the slider's space to the plot.
* Charts with a legend or color scale gain `legend_title`, as do their chart configurations: a bold title above left/right legends and vertical color bars, and before the first row of top/bottom legends and horizontal color bars. The default `NULL` draws no title.

# rtemis.draw 0.5.3

* Initial CRAN submission.
