# Plot function for an `RLum.Data.Curve` S4 class object

The function provides a standardised plot output for curve data of an
[RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
S4-class object. Only single curve data can be plotted with this
function.

## Usage

``` r
# S4 method for class 'RLum.Data.Curve'
plot_RLum(
  object,
  norm = FALSE,
  smooth = FALSE,
  auto_scale = FALSE,
  interactive = FALSE,
  par.local = TRUE,
  ...
)
```

## Arguments

- object:

  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
  (**required**): S4 object of class
  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md).

- norm:

  [logical](https://rdrr.io/r/base/logical.html)
  [character](https://rdrr.io/r/base/character.html) (*with default*):
  whether curve normalisation should occur (`FALSE` by default), or any
  of the normalisation methods provided by
  [normalise_RLum](https://r-lum.github.io/Luminescence/reference/normalise_RLum.md).

- smooth:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  provides automatic curve smoothing based on the internal function
  `.smoothing`.

- auto_scale:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*): if
  activated, auto scales `xlim` or `ylim` to the extent of the other. If
  both are set, no auto-scaling occurs.

- interactive:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  enables/disables interactive plotting mode using
  [plotly::plot_ly](https://rdrr.io/pkg/plotly/man/plot_ly.html).

- par.local:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  whether local graphical parameters should be used for plotting. If
  `TRUE` (default), the plot is shown in one column and one row;
  otherwise, global parameters set via
  [`par()`](https://rdrr.io/r/graphics/par.html) are inherited.

- ...:

  further arguments and graphical parameters that will be passed to
  [graphics::plot.default](https://rdrr.io/r/graphics/plot.default.html)
  and [graphics::par](https://rdrr.io/r/graphics/par.html).

## Value

Produces a plot.

## Note

Not all arguments of
[plot](https://rdrr.io/r/graphics/plot.default.html) will be passed.

## Function version

0.5.0

## See also

[plot](https://rdrr.io/r/graphics/plot.default.html),
[plot_RLum](https://r-lum.github.io/Luminescence/reference/plot_RLum.md),
[normalise_RLum](https://r-lum.github.io/Luminescence/reference/normalise_RLum.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. plot_RLum,RLum.Data.Curve-method(): Plot function
for an RLum.Data.Curve S4 class object. Function version 0.5.0. In:
Kreutzer, S., Burow, C., Dietze, M., Fuchs, M.C., Schmidt, C., Fischer,
M., Friedrich, J., Mercier, N., Philippe, A., Riedesel, S., Autzen, M.,
Mittelstrass, D., Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L.,
de Boer, A., Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence
Dating Data Analysis. R package version 1.4.0.
https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.CW_OSL_Curve, envir = environment())

## transform data.frame to RLum.Data.Curve object and plot it
temp <- as(ExampleData.CW_OSL_Curve, "RLum.Data.Curve")
plot_RLum(temp)

```
