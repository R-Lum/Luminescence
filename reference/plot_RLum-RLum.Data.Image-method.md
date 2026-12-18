# Plot function for an `RLum.Data.Image` S4 class object

The function provides very basic plot functionality for image data of an
[RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md)
object. For more sophisticated plotting, it is recommended to use more
powerful packages for image processing.

## Usage

``` r
# S4 method for class 'RLum.Data.Image'
plot_RLum(
  object,
  frames = NULL,
  plot.type = c("plot.raster", "contour"),
  par.local = TRUE,
  ...
)
```

## Arguments

- object:

  [RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md)
  (**required**): S4 object of class
  [RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md).

- frames:

  [numeric](https://rdrr.io/r/base/numeric.html) (*optional*): indices
  of frames to plot. If `NULL` (default) all frames are plotted.

- plot.type:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  one of `plot.raster` (default) or `contour`.

- par.local:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  whether local graphical parameters should be used for plotting. If
  `TRUE` (default), the plot is shown in one column and one row;
  otherwise, global parameters set via
  [`par()`](https://rdrr.io/r/graphics/par.html) are inherited.

- ...:

  further arguments and graphical parameters that will be passed to the
  specific plot functions. Standard supported parameters are `xlim`,
  `ylim`, `zlim`, `xlab`, `ylab`, `main`, `mtext`, `legend` (`TRUE` or
  `FALSE`), `col`, `cex`, `axes` (`TRUE` or `FALSE`), `zlim_image` (a
  vector of length 2 to set the range of the z-scale over different
  images), `stretch` (`"hist"`, `"lin"` or `NULL`), `digits`, scientific
  (`TRUE` or `FALSE`), `useRaster` (`TRUE` or `FALSE`).

## Value

Produces a plot.

## Note

The axes limits (`xlim`, `ylim`, `zlim`) work directly on the object, so
that regardless of the chosen limits, the image parameters can be
adjusted for best visibility. However, in particular for z-scale limits,
this is not always desirable; use `zlim_image` to maintain a particular
value range over a series of images.

## Supported plot types

**`plot.type = "plot.raster"`**

Uses the standard plot function of R
[graphics::image](https://rdrr.io/r/graphics/image.html). If wanted, the
image is enhanced using the argument `stretch` (possible values are
`"hist"` and `"lin"`, or `NULL` to do nothing). The argument
`useRaster = TRUE` is used by default, but can be set to `FALSE`.

**`plot.type = "contour"`**

This uses the function
[graphics::contour](https://rdrr.io/r/graphics/contour.html).

## Function version

0.3.1

## See also

[RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md),
[plot](https://rdrr.io/r/graphics/plot.default.html),
[plot_RLum](https://r-lum.github.io/Luminescence/reference/plot_RLum.md),
[graphics::image](https://rdrr.io/r/graphics/image.html),
[graphics::contour](https://rdrr.io/r/graphics/contour.html)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. plot_RLum,RLum.Data.Image-method(): Plot function
for an RLum.Data.Image S4 class object. Function version 0.3.1. In:
Kreutzer, S., Burow, C., Dietze, M., Fuchs, M.C., Schmidt, C., Fischer,
M., Friedrich, J., Mercier, N., Philippe, A., Riedesel, S., Autzen, M.,
Mittelstrass, D., Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L.,
de Boer, A., Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence
Dating Data Analysis. R package version 1.4.0.
https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.RLum.Data.Image, envir = environment())

## plot data
plot_RLum(ExampleData.RLum.Data.Image)

```
