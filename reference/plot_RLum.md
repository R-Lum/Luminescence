# Plotting of RLum-class objects

The function plots
[RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
objects by selecting the function that corresponds to the class of the
input object; each of these functions comes with its own set of
arguments, which are documented along with the respective function:

- For
  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
  objects:
  [plot_RLum,RLum.Analysis-method](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Analysis-method.md)

- For
  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
  objects:
  [plot_RLum,RLum.Data.Curve-method](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Data.Curve-method.md)

- For
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
  objects:
  [plot_RLum,RLum.Data.Spectrum-method](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Data.Spectrum-method.md)

- For
  [RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md)
  objects:
  [plot_RLum,RLum.Data.Image-method](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Data.Image-method.md)

- For
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  objects:
  [plot_RLum,RLum.Results-method](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Results-method.md)

## Usage

``` r
plot_RLum(object, ...)

# S4 method for class 'list'
plot_RLum(object, ...)

# S4 method for class 'matrix'
plot_RLum(object, ...)
```

## Arguments

- object:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  (**required**): object of class
  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  or a list of such objects. If a list is provided, the function tries
  to plot every object in the list according to its `RLum` class, after
  removing non-RLum objects.

- ...:

  further arguments and graphical parameters to pass to the specific
  plot functions. The only arguments that are supported directly are
  `main` (plot title) and `mtext` (plot subtitle), which can be provided
  as a list and the arguments in the list will be dispatched to the
  plots if `object` is of type `list` as well.

## Value

Produces a plot depending on the input object.

## Methods (by class)

- `plot_RLum(list)`: Plot method for a list of
  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  objects: after flattening sublists and removing non-RLum objects, each
  object is plotted according to its class. `main` and `mtext` can be
  provided as a list to specify different titles/subtitles for each
  object.

- `plot_RLum(matrix)`: A `matrix` containing count values of the
  spectrum. Note that row and column names are set automatically if not
  provided.

## Function version

0.7.0

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany)  
Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## How to cite

Kreutzer, S., Colombo, M., 2026. plot_RLum(): Plotting of RLum-class
objects. Function version 0.7.0. In: Kreutzer, S., Burow, C., Dietze,
M., Fuchs, M.C., Schmidt, C., Fischer, M., Friedrich, J., Mercier, N.,
Philippe, A., Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J.,
Galharret, J., Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A.,
2026. Luminescence: Comprehensive Luminescence Dating Data Analysis. R
package version 1.4.0. https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.CW_OSL_Curve, envir = environment())

## transform data.frame to RLum.Data.Curve object and plot it
temp <- as(ExampleData.CW_OSL_Curve, "RLum.Data.Curve")
plot_RLum(temp)

```
