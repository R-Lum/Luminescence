# Plot function for an `RLum.Analysis` S4 class object

The function provides a standardised plot output for curve data of an
[RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
object. As the function produces multiple plots, file output is
recommended (e.g., [pdf](https://rdrr.io/r/grDevices/pdf.html)).

## Usage

``` r
# S4 method for class 'RLum.Analysis'
plot_RLum(
  object,
  nrows = NULL,
  ncols = NULL,
  abline = NULL,
  combine = FALSE,
  records_max = NULL,
  curve.transformation = "None",
  plot_singlePanels = FALSE,
  ...,
  subset = NULL
)
```

## Arguments

- object:

  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
  (**required**): S4 object of class
  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md).

- nrows:

  [integer](https://rdrr.io/r/base/integer.html) (*optional*): number of
  rows in the plot output. If set to `NULL` the function tries to find a
  reasonable value.

- ncols:

  [integer](https://rdrr.io/r/base/integer.html) (*optional*): number of
  columns in the plot output. If set to `NULL` the function tries to
  find a reasonable value.

- abline:

  [list](https://rdrr.io/r/base/list.html) (*optional*): list of
  straight lines to add to the plot via the
  [abline](https://rdrr.io/r/graphics/abline.html) function, e.g.,
  `list(v = c(10, 100))` adds two vertical lines add 10 and 100 to all
  plots; in contrast `list(v = 10, v = 100)` adds a vertical at 10 to
  the first plot and a vertical line at 100 to the second.

- combine:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  allows to combine all
  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
  objects in one single plot.

- records_max:

  [integer](https://rdrr.io/r/base/integer.html) (*optional*): limits
  number of records shown when `combine = TRUE` is used. The first and
  last curves are always shown, the other curves shown are distributed
  evenly; this may result in fewer curves plotted than specified. This
  argument must be at least 2 to have an effect.

- curve.transformation:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  allows transforming CW-OSL and CW-IRSL curves to pseudo-LM curves via
  transformation functions. Allowed values are: `CW2pLM`, `CW2pLMi`,
  `CW2pHMi` and `CW2pPMi`, see details. If set to `None` (default), no
  transformation is applied.

- plot_singlePanels:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  global par settings are considered, normally this should end in one
  plot per page.

- ...:

  further arguments and graphical parameters will be passed to the
  `plot` function. Supported arguments: `main`, `mtext`, `log`, `lwd`,
  `lty` `type`, `pch`, `col`, `cex`, `norm` (see
  [plot_RLum,RLum.Data.Curve-method](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Data.Curve-method.md)),
  `sub`, `xlim`, `ylim`, `xlab`, `ylab`; for `combine = TRUE` also:
  `legend`, `legend.text`, `legend.pos` (typical values plus 'outside'),
  `legend.col`, `smooth`.

  All arguments can be provided as `vector` or `list` to gain in full
  control of all plot settings.

- subset:

  [list](https://rdrr.io/r/base/list.html) (*optional*): named list of
  elements to plot, to be passed directly to
  [get_RLum](https://r-lum.github.io/Luminescence/reference/get_RLum.md)
  (e.g., `subset = list(curveType = "measured")`).

## Value

Produces multiple plots.

## Note

Not all arguments available for
[plot](https://rdrr.io/r/graphics/plot.default.html) will be passed and
they partly do not behave in the way you might expect them to work. This
function was designed to serve as an overview plot, if you want to have
more control, extract the objects and plot them individually.

## The `curve.transformation` argument

This argument allows transforming continuous wave (CW) curves to pseudo
(linear) modulated curves. For the transformation, the functions of the
package are used. Currently, it is not possible to pass further
arguments to the transformation functions. The argument works only for
`ltype` `OSL` and `IRSL`.

**Note:** The curve transformation within this function works roughly,
i.e. every IRSL or OSL curve is transformed, without considering whether
it is measured with the PMT or not. However, for a fast look it might be
helpful.

## Function version

0.4.0

## See also

[plot](https://rdrr.io/r/graphics/plot.default.html),
[plot_RLum](https://r-lum.github.io/Luminescence/reference/plot_RLum.md),
[plot_RLum,RLum.Data.Curve-method](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Data.Curve-method.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. plot_RLum,RLum.Analysis-method(): Plot function for
an RLum.Analysis S4 class object. Function version 0.4.0. In: Kreutzer,
S., Burow, C., Dietze, M., Fuchs, M.C., Schmidt, C., Fischer, M.,
Friedrich, J., Mercier, N., Philippe, A., Riedesel, S., Autzen, M.,
Mittelstrass, D., Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L.,
de Boer, A., Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence
Dating Data Analysis. R package version 1.4.0.
https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.BINfileData, envir = environment())

## convert values for position 1
temp <- Risoe.BINfileData2RLum.Analysis(CWOSL.SAR.Data, pos = 1)

## combine TL curves in one plot
plot_RLum(
  temp,
  subset = list(recordType = "TL"),
  combine = TRUE,
  norm = TRUE,
  smooth = TRUE,
  abline = list(v = 110)
)

```
