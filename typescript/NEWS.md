# @rtemis/draw 0.17.0

## Calls that now stop

* Limits out of order, or of another length than two, in every chart: `ylim` of a bar chart, a boxplot, a line, a scatter, and a significance chart, `value_limits` of a heatmap and a spectrogram, and `freq_range` and `time_range` of a spectrogram. The error names the member and the values, such as `ylim must hold two increasing finite numbers, not [10, 0].` The axis was reversed, or the limits were left out.

## Exports that leave

* `ZOOM_SLIDER_ID`. `ZOOM_SLIDER_IDS` holds the ids of the zoom slider by its axis, `x` and `y`.

## New options

* One end of `xlim`, `ylim`, and `zlim` may be `null` and follows the data: `ylim: [0, null]` starts the axis at 0. A stated end beyond the data stops with an error that names both, such as `` `ylim` must start below 7.1, where the data set the end of the axis, not at 10. `` Two empty ends stop as well: leave the member unset. The option of each of these members states `contains`, what at least one of its ends is. `value_limits`, `freq_range`, and `time_range` take two numbers.

* An option of `CHART_OPTIONS` whose value names a column of the table, or an array of them, holds `"x-rtemis": { data_bound: "column_names" }`, and `required_to_draw: true` beside it where the chart is drawn only with a column there, such as `x` and `y` of a scatter chart. The schemas of the charts hold the same marks. A host adds the defaults, checks the required options, and then looks for the names in the table.

* `FIT_OPTIONS` of `@rtemis/draw/options`: the arguments of `fit_params` by the `fit` that takes them, `degree` of a polynomial, `span` of loess, and `k` and `engine` of a GAM, each with its type, bounds, default, and description.

* The option of each pair of limits states `maxItems: 2` beside `minItems: 2`.

* `square` takes an axis of categories or times. `lineAspect()` stopped without a numeric x axis; `equal_axes` still needs one.

* `canvasTitle()` gives the title of a chart that a host draws outside ECharts, a map or a network, in the type and at the place that the theme states, with the height it takes. `placeCanvasTitle()` gives its point in an image that the host draws.

* `buildNetworkGraph()` draws an edge list: `nodes` of a `GraphModel` is optional, and unset, the nodes are those that the edges name, the sources before the targets. Where no node has a `value`, each node's is its weighted degree. Where no edge has a `sign` and a weight is negative, each edge takes its weight's.

* `networkSettings()` gives the Sigma settings of a network, under which the sizes of `networkReducers()` are pixels.

* `attachNetworkLabels(sigma)` keeps the labels of a network apart in a Sigma renderer, and returns a function that ends it: a label that would overlap another is hidden, those of the nodes with the most connections stay first, and zooming in shows more. `networkLabels()` is the choice alone, for a host that draws the labels itself. Before, Sigma drew one label in each square of 100 pixels, where labels still overlapped and others were missing beside free space.

## Corrections

* The edges of a network have the width that `edge_scale` states, in pixels. The `size` of `edgeReducer()` is twice that width, since Sigma draws an edge at half its size. An SVG export of a host divides it by two.

* A `margin_*` member moves its own side alone. The sides that the config leaves out keep their defaults, and a fit narrows them with the surface. They took ECharts' own margins: 15% at the left, 10% at the right, and 80 pixels at the bottom. `square` and `equal_axes` take any of the four members, where they needed all.

* A spectrogram with `show_colorbar: false` takes the width of its color scale, and `fit()` finds the column of the scale in the built option, without `legendReserveRight` from the host.

* `layoutMapLegend()` gives the map the height below the title (`top`) for a legend over the map as well, and asks `covers()` for a box from the upper left corner of that map.

* A heatmap with missing cells is drawn right in a chart that a host updates with `replaceMerge`, also where the new option adds or removes a dendrogram. ECharts stopped with `xAxis "1" not found` and took no further option, or colored the values by the scale of the missing cells. The series of the missing cells has the name `"rtemis-missing-cells"` in place of that `id`.

* A funnel, a treemap, and a sunburst begin below their title and a legend above them, also where a host places the title lower or the theme gives it a larger type. The title ran into the chart.

* The zoom slider moves to the other axis with a bar chart or a boxplot that a host turns with `replaceMerge`. It stayed on the first axis, since the sliders of both axes had one id.

* The title of a color scale stands half a line above the scale's first label. It touched the label at the end of a vertical bar.

* The confidence band of a fit ends at its bounds. A thin streak ran from its first point down to the x axis where the points of the curve are closer than a pixel. A band is open where a bound is missing, and was filled down to the axis there.

* The title of an A3 diagram stands at one place in every fit. It moved by up to 6 pixels between the first fit and the next one, since the borders of the residues were measured before they had their scale, or while the residues moved.

# @rtemis/draw 0.16.0

## Members with a new name

The builders read the new names alone.

* Heatmap: `colorbar_orient` is `legend_orientation`. A color scale below the cells takes `legend_position: "bottom"` as well.

* Spectrogram: `colormap_reverse` is `reverse_colormap`, and the colormap `"diverging"` is `"theme"`.

* Heatmap and spectrogram: `zlim` is `value_limits`. `zlim` of the 3D scatter stays, the limits of its z axis.

* Sankey: `orient` is `orientation`.

* Scatter: `color_scale` is `color_scale_type`.

* Theme tokens: `axis_line_show` is `show_axis_lines`, and `color_scale_font_size` is `colorbar_font_size`.

## Exports that leave

* `valueLabel()`, `histogramValueLabel()`, `DENSITY_VALUE_LABEL`, and the type `MeasureMembers`. The builders name the axes: leave `xlab` and `ylab` unset.

## Changed defaults

* `base_font_size` of `lightThemeTokens()` and `darkThemeTokens()` is 14 pixels, from 12. `font_size` of a confusion chart and `label_font_size` of a Sankey diagram are 14 as well.

* `legend_position` is `"top-right"` in the options of the charts, but `"right"` for a heatmap and a spectrogram and `"bottom-right"` for a map. A host passes it to `fit()`, as `members.position`.

* `roll_fn` of a time series chart is `"mean"`, from `"none"`.

* An unset `xlab`, `ylab`, or `y2lab` of a bar, line, scatter, time series, boxplot, histogram, or density chart draws the name of the column, or of what the axis shows, such as "Count". An empty string draws no name.

## New options

* `@rtemis/draw/options` exports `CHART_OPTIONS` and `THEME_OPTIONS`: the type, the allowed values, the bounds, the default, and the description of each option, as data.

* `legend_orientation`, `"horizontal"` or `"vertical"`, for every chart with `legend_position` but the map. Unset follows the position. A host passes it to `fit()`, as `members.orientation`.

* `show_x_grid` and `show_y_grid` for every chart with axes but the heatmap and the spectrogram, and `show_z_grid` for the 3D scatter chart. Unset follows the type of the axis.

* `xlim` and `ylim` for the histogram, density, time series, and 3D scatter charts, and `zlim` for the last.

* `fit_per_group` for the 3D scatter chart. With groups and `false`, a surface without a color of its own is gray.

* `margin_top`, `margin_right`, `margin_bottom`, and `margin_left` for the time series and survival charts.

* `colormap` of a heatmap and a scatter chart takes the name of a scheme in `COLORMAPS`, and both take `reverse_colormap`.

* `CHART_OPTIONS` lists the values of `dist_method` and `hclust_method` of a heatmap, the methods of R's `dist()` and `hclust()`, and the types of the two members are these names.

* The theme tokens `title_coordinates` and `legend_coordinates` place the title and the legend anywhere on the chart, by two numbers from 0 to 1, from the left and from the bottom.

## Layout

* The derived y limits of a scatter and a line chart take in the fitted curves and their intervals. An interval that would take more than half of the axis beyond the points is cut.

* The y axis of the Manhattan view of a significance chart starts at zero, so the labels of the outcomes stand at its line.

* The labels in the cells of a confusion and a pairs chart stand from the first draw. They faded in, and those of heatmap cells again at every resize.

* `fit()` measures the labels of a vertical Sankey diagram in the global text style, where they have no font of their own. No word breaks before its last letter.

* A label of a vertical Sankey diagram, a class name of a confusion chart, and a line of a caption stay whole where they hold a letter outside ASCII, such as "ü" or an en dash, and on a page that measures fonts slowly.

* `fit()` gives a radar chart the largest radius, up to the built one, at which the names of the indicators clear the title, the legend, and the edges of the surface.

* An axis over dates labels its first or last date where it falls on a tick.
