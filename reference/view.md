# Convenience data visualisation function

The function invokes the
[utils::View](https://rdrr.io/r/utils/View.html) function tailored to
objects in the package. If started from RStudio, it uses the RStudio
viewer.

## Usage

``` r
view(object, ...)

# S4 method for class 'RLum.Analysis'
view(object, ...)

# S4 method for class 'RLum.Data'
view(object, ...)

# S4 method for class 'RLum.Results'
view(object, element = 1, ...)

# S4 method for class 'Risoe.BINfileData'
view(object, ...)
```

## Arguments

- object:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  (**required**): the object to view.

- ...:

  further arguments passed to the specific class method.

- element:

  [integer](https://rdrr.io/r/base/integer.html) (*with default*): index
  of the element to display.

## Value

The data is shown in the viewer.

## Methods (by class)

- `view(RLum.Analysis)`: View method for
  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
  objects.

- `view(RLum.Data)`: View method for
  [RLum.Data](https://r-lum.github.io/Luminescence/reference/RLum.Data-class.md)
  objects.

- `view(RLum.Results)`: View method for
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  objects.

- `view(Risoe.BINfileData)`: View method for
  [Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md)
  objects.

## Function version

0.1.0

## See also

[`utils::View()`](https://rdrr.io/r/utils/View.html)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. view(): Convenience data visualisation function.
Function version 0.1.0. In: Kreutzer, S., Burow, C., Dietze, M., Fuchs,
M.C., Schmidt, C., Fischer, M., Friedrich, J., Mercier, N., Philippe,
A., Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J., Galharret,
J., Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A., 2026.
Luminescence: Comprehensive Luminescence Dating Data Analysis. R package
version 1.4.0. https://r-lum.github.io/Luminescence/
