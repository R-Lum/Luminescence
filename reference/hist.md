# Simple histograms of RLum-class objects

Simple histograms of RLum-class objects

## Usage

``` r
# S4 method for class 'RLum.Analysis'
hist(x, ...)

# S4 method for class 'RLum.Data'
hist(x, ...)

# S4 method for class 'RLum.Data.Curve'
hist(x, ...)

# S4 method for class 'RLum.Results'
hist(x, ...)
```

## Arguments

- x:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  (**required**): S4 object of class `RLum`.

- ...:

  further arguments passed to
  [graphics::hist](https://rdrr.io/r/graphics/hist.html) (or to the
  specific class methods).

## Value

- [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md):
  a list of histograms, one for each record's data.

&nbsp;

- [RLum.Data](https://r-lum.github.io/Luminescence/reference/RLum.Data-class.md):
  the histogram of the object's `data` slot.

&nbsp;

- [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md):
  the histogram of the 2nd column of the data matrix.

&nbsp;

- [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md):
  the histogram of the data via
  [plot_Histogram](https://r-lum.github.io/Luminescence/reference/plot_Histogram.md).

## Function version

0.1.0

## See also

[plot_Histogram](https://r-lum.github.io/Luminescence/reference/plot_Histogram.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany)  
Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## How to cite

Kreutzer, S., Colombo, M., 2026. hist(): Simple histograms of RLum-class
objects. Function version 0.1.0. In: Kreutzer, S., Burow, C., Dietze,
M., Fuchs, M.C., Schmidt, C., Fischer, M., Friedrich, J., Mercier, N.,
Philippe, A., Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J.,
Galharret, J., Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A.,
2026. Luminescence: Comprehensive Luminescence Dating Data Analysis. R
package version 1.4.0. https://r-lum.github.io/Luminescence/
