# Function to create an abanico plot

The abanico plot provides a comprehensive presentation of data precision
and its dispersion around a central value, and can also display a kernel
density estimate, histogram and/or dot plot of the dose values.

## Usage

``` r
plot_AbanicoPlot(
  data,
  log.z = TRUE,
  z.0 = c("mean.weighted", "mean", "median"),
  dispersion = c("qr", "sd", "2sd"),
  plot.ratio = 0.75,
  rotate = FALSE,
  mtext = "",
  summary = c("n", "in.2s"),
  summary.pos = "sub",
  summary.method = c("MCM", "weighted", "unweighted"),
  legend = NULL,
  legend.pos = "topleft",
  stats = NULL,
  rug = FALSE,
  kde = TRUE,
  hist = FALSE,
  dots = FALSE,
  boxplot = FALSE,
  y.axis = TRUE,
  error.bars = FALSE,
  bar = NULL,
  bar.col = NULL,
  polygon.col = NULL,
  grid.col = NULL,
  line = NULL,
  line.col = NULL,
  line.lty = NULL,
  line.label = NULL,
  frame = 1,
  interactive = FALSE,
  ...
)
```

## Arguments

- data:

  [data.frame](https://rdrr.io/r/base/data.frame.html) or
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  object (**required**): for `data.frame` two columns: De (`data[,1]`)
  and De error (`data[,2]`). To plot several data sets in one plot the
  data sets must be provided as `list`, e.g. `list(data.1, data.2)`.
  Rows with `NA` values will be removed prior to plotting.  
  For some
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  objects, one or more lines (and corresponding labels) are drawn
  automatically:

  - [calc_AverageDose](https://r-lum.github.io/Luminescence/reference/calc_AverageDose.md)
    (ADM)

  - [calc_CentralDose](https://r-lum.github.io/Luminescence/reference/calc_CentralDose.md)
    (CDM)

  - [calc_MaxDose](https://r-lum.github.io/Luminescence/reference/calc_MinDose.md)
    (MDM)

  - [calc_MinDose](https://r-lum.github.io/Luminescence/reference/calc_MinDose.md)
    (MAM)

  - [calc_FiniteMixture](https://r-lum.github.io/Luminescence/reference/calc_FiniteMixture.md)
    Alternative labels can be set via the `line.label` option. This
    behaviour can be suppressed altogether by setting `line = NA`.

- log.z:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  display the z-axis in logarithmic scale (`TRUE` by default). The
  setting is automatically reset to `FALSE` if any zero values appear in
  the De column.

- z.0:

  [character](https://rdrr.io/r/base/character.html) or
  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  User-defined central value used for centring of data. One of
  `"mean.weighted"` (default), `"mean"`and `"median"`, or a single
  numeric value (not its logarithm).

- dispersion:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  measure of dispersion used to draw the scatter polygon. Can be one of
  the following:

  - `"qr"` (quartile range, default)

  - `"sd"` (standard deviation)

  - `"2sd"` (2 standard deviations)

  - `"pNN"` (symmetric percentile range, with `NN` being the lower
    percentile, e.g. `"p05"` indicates the range between 5 and 95 %, or
    `"p10"` indicates the range between 10 and 90 %)

  The default is `"qr"`. Note that `"sd"` and `"2sd"` are only
  meaningful in combination with `"z.0 = 'mean'"` because the unweighted
  mean is used to centre the polygon.

- plot.ratio:

  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  Relative space, given to the radial versus the cartesian plot part,
  default is 0.75.

- rotate:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  Option to turn the plot by 90 degrees.

- mtext:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  additional text below the plot title.

- summary:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  add statistic measures of centrality and dispersion to the plot. Can
  be one or more of several keywords. See details for available
  keywords. Results differ depending on the log-option for the z-scale
  (see details).

- summary.pos:

  [numeric](https://rdrr.io/r/base/numeric.html) or
  [character](https://rdrr.io/r/base/character.html) (*with default*):
  optional position coordinates or keyword (e.g. `"topright"`) for the
  statistical summary. Alternatively, the keyword `"sub"` may be
  specified to place the summary below the plot header. However, this
  latter option in only possible if `mtext` is not used.

- summary.method:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  keyword indicating the method used to calculate the statistic summary.
  One of `"MCM"` (default), `"weighted"` or `"unweighted"`. See
  [calc_Statistics](https://r-lum.github.io/Luminescence/reference/calc_Statistics.md)
  for details.

- legend:

  [character](https://rdrr.io/r/base/character.html) vector
  (*optional*): legend content to be added to the plot.

- legend.pos:

  [numeric](https://rdrr.io/r/base/numeric.html) or
  [character](https://rdrr.io/r/base/character.html) (*with default*):
  optional position coordinates or keyword (e.g. `"topright"`) for the
  legend to be plotted.

- stats:

  [character](https://rdrr.io/r/base/character.html): additional labels
  of statistically important values in the plot. Can be one or more of
  the following:

  - `"min"`

  - `"max"`

  - `"median"`

- rug:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  Option to add a rug to the KDE part, to indicate the location of
  individual values.

- kde:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  Option to add a KDE plot to the dispersion part (`TRUE` by default).
  The smoothing bandwidth can be controlled by setting the `bw` argument
  (`"SJ"` by default; see
  [stats::density](https://rdrr.io/r/stats/density.html) for details).

- hist:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  Option to add a histogram to the dispersion part. Only meaningful when
  only one data set is plotted. The number of cells in the histogram can
  be controlled by setting the `breaks` argument (see
  [graphics::hist](https://rdrr.io/r/graphics/hist.html) for details).

- dots:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  Option to add a dot plot to the dispersion part. If number of dots
  exceeds space in the dispersion part, a square indicates this.

- boxplot:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  Option to add a boxplot to the dispersion part, default is `FALSE`.

- y.axis:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  option to hide standard y-axis labels and show 0 only, useful for data
  with small scatter. To suppress the y-axis entirely, use `yaxt == 'n'`
  (the standard [graphics::par](https://rdrr.io/r/graphics/par.html)
  setting) instead.

- error.bars:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  Option to show De-errors as error bars on De-points. Useful in
  combination with `y.axis = FALSE, bar = FALSE`.

- bar:

  [numeric](https://rdrr.io/r/base/numeric.html) or
  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  option to add one or more dispersion bars (i.e., bar showing the
  2-sigma range) centred at the defined values. By default a bar is
  drawn according to `"z.0"`. To omit the bar set `"bar = FALSE"`.

- bar.col:

  [character](https://rdrr.io/r/base/character.html) or
  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  colour of the dispersion bar (`"grey60"` by default).

- polygon.col:

  [character](https://rdrr.io/r/base/character.html) or
  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  colour of the polygon showing the data scatter (`"grey80"` by
  default). Sometimes this polygon may be omitted for clarity, which can
  be achieved by setting it to `NA`.

- grid.col:

  [character](https://rdrr.io/r/base/character.html) or
  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  colour of the grid lines (originating at `[0,0]` and stretching to the
  z-scale) (`"grey80"` by default). A vector of length 2 can be used to
  specify different colours for the major and minor grid lines. To
  disable grid lines, set it to `NA`.

- line:

  [numeric](https://rdrr.io/r/base/numeric.html) or
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md):
  numeric values of the additional lines to be added. This can be set to
  `NA` to suppress the line added automatically by some `RLum.Results`
  objects.

- line.col:

  [character](https://rdrr.io/r/base/character.html) or
  [numeric](https://rdrr.io/r/base/numeric.html): colour of the
  additional lines.

- line.lty:

  [integer](https://rdrr.io/r/base/integer.html): line type of
  additional lines.

- line.label:

  [character](https://rdrr.io/r/base/character.html): labels for the
  additional lines.

- frame:

  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*): the
  plot frame type, one of the following:

  - 0: no frame

  - 1: frame originates at 0,0 and runs along min/max isochrons
    (default)

  - 2: frame embraces the 2-sigma bar

  - 3: frame embraces the entire plot as a rectangle

- interactive:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  create an interactive abanico plot (requires the `'plotly'` package).

- ...:

  further arguments and graphical parameters to control the plot output.
  Supported are: `main`, `sub`, `ylab`, `xlab`, `zlab`, `xlim`, `ylim`,
  `zlim`, `cex`, `pt.cex` (point size), `lty`, `lwd`, `pch`, `col`,
  `at`, `bw`, and `breaks`. `xlab` must be a vector of length two,
  specifying the upper and lower x-axis labels.

  Please note that in the interactive mode, if you are using an
  expression, the `zlab` must use HTML tags, such as `D<sub>e</sub>` for
  `D[e]`.

## Value

Returns a plot object and, optionally, a list with plot calculus data.

## Details

The abanico plot is a combination of the classic radial plot
[plot_RadialPlot](https://r-lum.github.io/Luminescence/reference/plot_RadialPlot.md)
and a kernel density estimate plot (e.g
[plot_KDE](https://r-lum.github.io/Luminescence/reference/plot_KDE.md).
It allows straightforward visualisation of data precision, error scatter
around a user-defined central value and the combined distribution of the
values, on the actual scale of the measured data (e.g. seconds,
equivalent dose, years). The principle of the plot is shown in Galbraith
& Green (1990). The function authors are thankful for the
thought-provoking figure in this article.

The semi circle (z-axis) of the classic radial plot is bent to a
straight line here, which actually is the basis for combining this polar
(radial) part of the plot with any other Cartesian visualisation method
(KDE, histogram, PDF and so on). Note that the plot allows displaying
two measures of distribution. One is the 2-sigma bar, which illustrates
the spread in value errors, and the other is the polygon, which
stretches over both parts of the abanico plot (polar and Cartesian) and
illustrates the actual spread in the values themselves.

Since the 2-sigma-bar is a polygon, it can be (and is) filled with
shaded lines. To change density (lines per inch, default is 15) and
angle (default is 45 degrees) of the shading lines, specify these
parameters. See
[graphics::polygon](https://rdrr.io/r/graphics/polygon.html) for further
help.

The proportion of the polar part and the cartesian part of the abanico
plot can be modified for display reasons (`plot.ratio = 0.75`). By
default, the polar part spreads over 75 % and leaves 25 % for the part
that shows the KDE graph.

The abanico plot supports other than the weighted mean as measure of
centrality. When it is obvious that the data is not (log-)normally
distributed, the mean (weighted or not) cannot be a valid measure of
centrality and hence central dose. Accordingly, the median and the
weighted median can be chosen as well to represent a proper measure of
centrality (e.g. `centrality = "median.weighted"`). Also user-defined
numeric values (e.g. from the central age model) can be used if this
appears appropriate.

### Statistics summary

A statistic summary, i.e. a collection of statistic measures of
centrality and dispersion (and further measures) can be added by
specifying one or more of the following keywords in the `summary`
argument:

- `"n"` (number of samples)

- `"mean"` (mean De value)

- `"median"` (median of the De values)

- `"sd.abs"` (absolute standard deviation)

- `"sd.rel"` (relative standard deviation in percent)

- `"se.abs"` (absolute standard error)

- `"se.rel"` (relative standard error)

- `"in.2s"` (percent of samples in 2-sigma range)

- `"q.25"` (25% percentile)

- `"q.75"` (75% percentile)

- `"skewness"` (skewness)

- `"kurtosis"` (kurtosis)

**Note:** the input data for the statistic summary is sent to the
function
[calc_Statistics](https://r-lum.github.io/Luminescence/reference/calc_Statistics.md)
depending on the log-option for the z-scale. If `"log.z = TRUE"`, the
summary is based on the logarithms of the input data. If
`"log.z = FALSE"` the linearly scaled data is used.

**Note:**
[calc_Statistics](https://r-lum.github.io/Luminescence/reference/calc_Statistics.md)
calculates these statistic measures in three different ways:
`unweighted`, `weighted` and `MCM-based` (i.e., based on Monte Carlo
Methods). By default, the MCM-based version is used. If you wish to use
another method, indicate this with the appropriate keyword using the
argument `summary.method`.

### Other arguments

The optional parameter `layout` allows more sophisticated ways to modify
the entire plot. Each element of the plot can be addressed and its
properties can be defined. This includes font type, size and decoration,
colours and sizes of all plot items. To infer the definition of a
specific layout style cf.
[get_Layout](https://r-lum.github.io/Luminescence/reference/get_Layout.md)
or type, e.g. for the layout type `"journal"`. A layout type can be
modified by the user by assigning new values to the list object.

It is possible for the z-scale to specify where ticks are to be drawn by
using the parameter `at`, e.g. `at = seq(80, 200, 20)`, cf. function
documentation of `axis`. Specifying tick positions manually overrides a
`zlim`-definition.

## Function version

0.1.27

## How to cite

Dietze, M., Kreutzer, S., Colombo, M., 2026. plot_AbanicoPlot():
Function to create an abanico plot. Function version 0.1.27. In:
Kreutzer, S., Burow, C., Dietze, M., Fuchs, M.C., Schmidt, C., Fischer,
M., Friedrich, J., Mercier, N., Philippe, A., Riedesel, S., Autzen, M.,
Mittelstrass, D., Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L.,
de Boer, A., Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence
Dating Data Analysis. R package version 1.4.0.
https://r-lum.github.io/Luminescence/

## References

Galbraith, R. & Green, P., 1990. Estimating the component ages in a
finite mixture. International Journal of Radiation Applications and
Instrumentation. Part D. Nuclear Tracks and Radiation Measurements 17
(3), 197-206.

Dietze, M., Kreutzer, S., Burow, C., Fuchs, M.C., Fischer, M., Schmidt,
C., 2015. The abanico plot: visualising chronometric data with
individual standard errors. Quaternary Geochronology.
[doi:10.1016/j.quageo.2015.09.003](https://doi.org/10.1016/j.quageo.2015.09.003)

## See also

[plot_RadialPlot](https://r-lum.github.io/Luminescence/reference/plot_RadialPlot.md),
[plot_KDE](https://r-lum.github.io/Luminescence/reference/plot_KDE.md),
[plot_Histogram](https://r-lum.github.io/Luminescence/reference/plot_Histogram.md),
[plot_ViolinPlot](https://r-lum.github.io/Luminescence/reference/plot_ViolinPlot.md)

## Author

Michael Dietze, GFZ Potsdam (Germany)  
Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany)  
Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
Inspired by a plot introduced by Galbraith & Green (1990) , RLum
Developer Team

## Examples

``` r
## load example data and recalculate to Gray
data(ExampleData.DeValues, envir = environment())
ExampleData.DeValues <- ExampleData.DeValues$CA1

## plot the example data straightforward
plot_AbanicoPlot(data = ExampleData.DeValues)


## now with linear z-scale
plot_AbanicoPlot(data = ExampleData.DeValues,
                 log.z = FALSE)


## now with output of the plot parameters
plot1 <- plot_AbanicoPlot(data = ExampleData.DeValues)

str(plot1)
#> List of 10
#>  $ xlim         : num [1:2] 0 16.1
#>  $ ylim         : num [1:2] -36.8 15.9
#>  $ zlim         : num [1:2] 17.4 132.9
#>  $ polar.box    : num [1:4] 0 16.1 16.1 16.1
#>  $ cartesian.box: num [1:4] 16.6 20.4 -20.5 12.2
#>  $ plot.ratio   : num 0.788
#>  $ data         :List of 1
#>   ..$ :'data.frame': 62 obs. of  10 variables:
#>   .. ..$ De               : num [1:62] 19.7 26.2 31.5 31.9 36.2 ...
#>   .. ..$ error            : num [1:62] 2.14 2.04 2.34 2.34 2.95 3.15 8.22 3.23 4.43 4.43 ...
#>   .. ..$ z                : num [1:62] 2.98 3.27 3.45 3.46 3.59 ...
#>   .. ..$ se               : num [1:62] 0.1086 0.0779 0.0743 0.0732 0.0816 ...
#>   .. ..$ z.central        : num [1:62] 4.13 4.13 4.13 4.13 4.13 ...
#>   .. ..$ precision        : num [1:62] 9.21 12.84 13.45 13.65 12.26 ...
#>   .. ..$ std.estimate     : num [1:62] -10.58 -11.1 -9.15 -9.09 -6.64 ...
#>   .. ..$ std.estimate.plot: num [1:62] -10.58 -11.1 -9.15 -9.09 -6.64 ...
#>   .. ..$ weights          : num [1:62] 0.0161 0.0161 0.0161 0.0161 0.0161 ...
#>   .. ..$ data.in.2s       : logi [1:62] FALSE FALSE FALSE FALSE FALSE FALSE ...
#>  $ data.global  :'data.frame':   62 obs. of  10 variables:
#>   ..$ De               : num [1:62] 19.7 26.2 31.5 31.9 36.2 ...
#>   ..$ error            : num [1:62] 2.14 2.04 2.34 2.34 2.95 3.15 8.22 3.23 4.43 4.43 ...
#>   ..$ z                : num [1:62] 2.98 3.27 3.45 3.46 3.59 ...
#>   ..$ se               : num [1:62] 0.1086 0.0779 0.0743 0.0732 0.0816 ...
#>   ..$ z.central        : num [1:62] 4.13 4.13 4.13 4.13 4.13 ...
#>   ..$ precision        : num [1:62] 9.21 12.84 13.45 13.65 12.26 ...
#>   ..$ std.estimate     : num [1:62] -10.58 -11.1 -9.15 -9.09 -6.64 ...
#>   ..$ std.estimate.plot: num [1:62] -10.58 -11.1 -9.15 -9.09 -6.64 ...
#>   ..$ weights          : num [1:62] 0.0161 0.0161 0.0161 0.0161 0.0161 ...
#>   ..$ idx.dataset      : int [1:62] 1 1 1 1 1 1 1 1 1 1 ...
#>  $ KDE          :List of 1
#>   ..$ : num [1:514, 1:2] 2.86 2.86 2.86 2.87 2.87 ...
#>  $ par          :List of 66
#>   ..$ xlog     : logi FALSE
#>   ..$ ylog     : logi FALSE
#>   ..$ adj      : num 0.5
#>   ..$ ann      : logi TRUE
#>   ..$ ask      : logi FALSE
#>   ..$ bg       : chr "white"
#>   ..$ bty      : chr "o"
#>   ..$ cex      : num 1
#>   ..$ cex.axis : num 1
#>   ..$ cex.lab  : num 1
#>   ..$ cex.main : num 1.2
#>   ..$ cex.sub  : num 1
#>   ..$ col      : chr "black"
#>   ..$ col.axis : chr "black"
#>   ..$ col.lab  : chr "black"
#>   ..$ col.main : chr "black"
#>   ..$ col.sub  : chr "black"
#>   ..$ crt      : num 0
#>   ..$ err      : int 0
#>   ..$ family   : chr ""
#>   ..$ fg       : chr "black"
#>   ..$ fig      : num [1:4] 0 1 0 1
#>   ..$ fin      : num [1:2] 6.67 6.67
#>   ..$ font     : int 1
#>   ..$ font.axis: int 1
#>   ..$ font.lab : int 1
#>   ..$ font.main: int 2
#>   ..$ font.sub : int 1
#>   ..$ lab      : int [1:3] 5 5 7
#>   ..$ las      : int 0
#>   ..$ lend     : chr "round"
#>   ..$ lheight  : num 1
#>   ..$ ljoin    : chr "round"
#>   ..$ lmitre   : num 10
#>   ..$ lty      : chr "solid"
#>   ..$ lwd      : num 1
#>   ..$ mai      : num [1:4] 0.9 0.9 0.7 1.4
#>   ..$ mar      : num [1:4] 4.5 4.5 3.5 7
#>   ..$ mex      : num 1
#>   ..$ mfcol    : int [1:2] 1 1
#>   ..$ mfg      : int [1:4] 1 1 1 1
#>   ..$ mfrow    : int [1:2] 1 1
#>   ..$ mgp      : num [1:3] 3 1 0
#>   ..$ mkh      : num 0.001
#>   ..$ new      : logi FALSE
#>   ..$ oma      : num [1:4] 0 0 0 0
#>   ..$ omd      : num [1:4] 0 1 0 1
#>   ..$ omi      : num [1:4] 0 0 0 0
#>   ..$ pch      : int 1
#>   ..$ pin      : num [1:2] 4.37 5.07
#>   ..$ plt      : num [1:4] 0.135 0.79 0.135 0.895
#>   ..$ ps       : int 12
#>   ..$ pty      : chr "m"
#>   ..$ smo      : num 1
#>   ..$ srt      : num 0
#>   ..$ tck      : num NA
#>   ..$ tcl      : num -0.5
#>   ..$ usr      : num [1:4] 0 20.4 -36.8 15.9
#>   ..$ xaxp     : num [1:3] 0 20 4
#>   ..$ xaxs     : chr "r"
#>   ..$ xaxt     : chr "s"
#>   ..$ xpd      : logi TRUE
#>   ..$ yaxp     : num [1:3] -30 10 4
#>   ..$ yaxs     : chr "r"
#>   ..$ yaxt     : chr "s"
#>   ..$ ylbias   : num 0.2
plot1$zlim
#> [1]  17.41711 132.85700

## now with adjusted z-scale limits
plot_AbanicoPlot(data = ExampleData.DeValues,
                 zlim = c(10, 200))


## now with adjusted x-scale limits
plot_AbanicoPlot(data = ExampleData.DeValues,
                 xlim = c(0, 20))


## now with rug to indicate individual values in KDE part
plot_AbanicoPlot(data = ExampleData.DeValues,
                 rug = TRUE)


## now with a smaller bandwidth for the KDE plot
plot_AbanicoPlot(data = ExampleData.DeValues,
                 bw = 0.04)


## now with a histogram instead of the KDE plot
plot_AbanicoPlot(data = ExampleData.DeValues,
                 hist = TRUE,
                 kde = FALSE)


## now with a KDE plot and histogram with manual number of bins
plot_AbanicoPlot(data = ExampleData.DeValues,
                 hist = TRUE,
                 breaks = 20)


## now with a KDE plot and a dot plot
plot_AbanicoPlot(data = ExampleData.DeValues,
                 dots = TRUE)


## now with user-defined plot ratio
plot_AbanicoPlot(data = ExampleData.DeValues,
                 plot.ratio = 0.5)

## now with user-defined central value
plot_AbanicoPlot(data = ExampleData.DeValues,
                 z.0 = 70)


## now with median as central value
plot_AbanicoPlot(data = ExampleData.DeValues,
                 z.0 = "median")


## now with the 17-83 percentile range as definition of scatter
plot_AbanicoPlot(data = ExampleData.DeValues,
                 z.0 = "median",
                 dispersion = "p17")


## now with user-defined green line for minimum age model
CAM <- calc_CentralDose(ExampleData.DeValues,
                        plot = FALSE)
#> 
#>  [calc_CentralDose]
#> 
#> ----------- meta data ----------------
#>  n:                       62
#>  log:                     TRUE
#> ----------- dose estimate ------------
#>  abs. central dose:       65.71
#>  abs. SE:                 3.05
#>  rel. SE [%]:             4.65
#> ----------- overdispersion -----------
#>  abs. OD:                 22.79
#>  abs. SE:                 2.27
#>  OD [%]:                  34.69
#>  SE [%]:                  3.46
#> -------------------------------------
#> 
plot_AbanicoPlot(data = CAM,
                 line.col = "darkseagreen")


## now create plot with legend, colour, different points and smaller scale
plot_AbanicoPlot(data = ExampleData.DeValues,
                 legend = "Sample 1",
                 col = "tomato4",
                 bar.col = "peachpuff",
                 pch = "R",
                 cex = 0.8)


## now without 2-sigma bar, polygon, grid lines and central value line
plot_AbanicoPlot(data = ExampleData.DeValues,
                 bar.col = FALSE,
                 polygon.col = NA,
                 grid.col = FALSE,
                 y.axis = FALSE,
                 lwd = 0)


## now with direct display of De errors, without 2-sigma bar
plot_AbanicoPlot(data = ExampleData.DeValues,
                 bar.col = FALSE,
                 ylab = "",
                 y.axis = FALSE,
                 error.bars = TRUE)


## now with user-defined axes labels
plot_AbanicoPlot(data = ExampleData.DeValues,
                 xlab = c("Data error (%)",
                          "Data precision"),
                 ylab = "Scatter",
                 zlab = "Equivalent dose [Gy]")


## now with minimum, maximum and median value indicated
plot_AbanicoPlot(data = ExampleData.DeValues,
                 stats = c("min", "max", "median"))


## now with a brief statistical summary as subheader
plot_AbanicoPlot(data = ExampleData.DeValues,
                 summary = c("n", "in.2s"))


## now with another statistical summary
plot_AbanicoPlot(data = ExampleData.DeValues,
                 summary = c("mean.weighted", "median"),
                 summary.pos = "topleft")


## now a plot with two 2-sigma bars for one data set
plot_AbanicoPlot(data = ExampleData.DeValues,
                 bar = c(30, 100))


## now the data set is split into sub-groups, one is manipulated
data.1 <- ExampleData.DeValues[1:30,]
data.2 <- ExampleData.DeValues[31:62,] * 1.3

## now a common dataset is created from the two subgroups
data.3 <- list(data.1, data.2)

## now the two data sets are plotted in one plot
plot_AbanicoPlot(data = data.3)


## now with some graphical modification
plot_AbanicoPlot(data = data.3,
                 z.0 = "median",
                 col = c("steelblue4", "orange4"),
                 bar.col = c("steelblue3", "orange3"),
                 polygon.col = c("steelblue1", "orange1"),
                 pch = c(2, 6),
                 angle = c(30, 50),
                 summary = c("n", "in.2s", "median"))


## create Abanico plot with predefined layout definition
plot_AbanicoPlot(data = ExampleData.DeValues,
                 layout = "journal")


## now with predefined layout definition and further modifications
plot_AbanicoPlot(
 data = data.3,
 z.0 = "median",
 layout = "journal",
 col = c("steelblue4", "orange4"),
 bar.col = adjustcolor(c("steelblue3", "orange3"),
                         alpha.f = 0.5),
 polygon.col = c("steelblue3", "orange3"))


## for further information on layout definitions see documentation
## of function get_Layout()

## now with manually added plot content
## create empty plot with numeric output
AP <- plot_AbanicoPlot(data = ExampleData.DeValues,
                       pch = NA)

## identify data in 2 sigma range
in_2sigma <- AP$data[[1]]$data.in.2s

## restore function-internal plot parameters
par(AP$par)

## add points inside 2-sigma range
points(x = AP$data[[1]]$precision[in_2sigma],
       y = AP$data[[1]]$std.estimate.plot[in_2sigma],
       pch = 16)

## add points outside 2-sigma range
points(x = AP$data[[1]]$precision[!in_2sigma],
       y = AP$data[[1]]$std.estimate.plot[!in_2sigma],
       pch = 1)

```
