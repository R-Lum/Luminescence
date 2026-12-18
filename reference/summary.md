# Summary of RLum-class objects

Summary of RLum-class objects

## Usage

``` r
# S4 method for class 'RLum.Analysis'
summary(object, ...)

# S4 method for class 'RLum.Data'
summary(object, ...)

# S4 method for class 'RLum.Results'
summary(object, ...)
```

## Arguments

- object:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  (**required**): S4 object of class `RLum`.

- ...:

  further arguments passed to
  [base::summary](https://rdrr.io/r/base/summary.html).

## Value

- [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md):
  a list with the summary of each record.

&nbsp;

- [RLum.Data](https://r-lum.github.io/Luminescence/reference/RLum.Data-class.md):
  the summary of the object's `data` slot.

&nbsp;

- [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md):
  the data stored in the object (via
  [get_RLum](https://r-lum.github.io/Luminescence/reference/get_RLum.md)).

## Function version

0.1.0

## Author

Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## How to cite

Colombo, M., 2026. summary(): Summary of RLum-class objects. Function
version 0.1.0. In: Kreutzer, S., Burow, C., Dietze, M., Fuchs, M.C.,
Schmidt, C., Fischer, M., Friedrich, J., Mercier, N., Philippe, A.,
Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J., Galharret, J.,
Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A., 2026.
Luminescence: Comprehensive Luminescence Dating Data Analysis. R package
version 1.4.0. https://r-lum.github.io/Luminescence/
