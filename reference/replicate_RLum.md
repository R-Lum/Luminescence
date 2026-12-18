# General replication function for RLum-class objects

The function replicates
[RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
objects and returns a list of such objects.

## Usage

``` r
replicate_RLum(object, times = 1)

# S4 method for class 'RLum'
replicate_RLum(object, times = 1)
```

## Arguments

- object:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  (**required**): an
  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  object.

- times:

  [integer](https://rdrr.io/r/base/integer.html) (*optional*): number of
  times each element should be repeated.

## Value

A [list](https://rdrr.io/r/base/list.html) with the object repeated.

## Methods (by class)

- `replicate_RLum(RLum)`: Replication method for
  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  objects.

## Function version

0.1.0

## See also

[RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. replicate_RLum(): General replication function for
RLum-class objects. Function version 0.1.0. In: Kreutzer, S., Burow, C.,
Dietze, M., Fuchs, M.C., Schmidt, C., Fischer, M., Friedrich, J.,
Mercier, N., Philippe, A., Riedesel, S., Autzen, M., Mittelstrass, D.,
Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L., de Boer, A.,
Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence Dating Data
Analysis. R package version 1.4.0. https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.RLum.Analysis, envir = environment())

## replicate a curve three times
replicated <- replicate_RLum(IRSAR.RF.Data[[1]], times = 3)
length(replicated)
#> [1] 3
```
