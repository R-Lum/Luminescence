# Names of RLum-class and Risoe-class objects

Names of RLum-class and Risoe-class objects

## Usage

``` r
# S4 method for class 'RLum.Analysis'
names(x)

# S4 method for class 'RLum.Data'
names(x)

# S4 method for class 'RLum.Results'
names(x)

# S4 method for class 'Risoe.BINfileData'
names(x)
```

## Arguments

- x:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  or
  [Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md)
  (**required**): S4 object.

## Value

- [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md):
  the names of the objects stored in its records.

&nbsp;

- [RLum.Data](https://r-lum.github.io/Luminescence/reference/RLum.Data-class.md):
  the names of the object's `info` slot.

&nbsp;

- [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md):
  the names of the object's `data` slot.

&nbsp;

- [Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md):
  the `LTYPE` field of the curves stored in the object

## Function version

0.1.0

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany)  
Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## How to cite

Kreutzer, S., Colombo, M., 2026. names(): Names of RLum-class and
Risoe-class objects. Function version 0.1.0. In: Kreutzer, S., Burow,
C., Dietze, M., Fuchs, M.C., Schmidt, C., Fischer, M., Friedrich, J.,
Mercier, N., Philippe, A., Riedesel, S., Autzen, M., Mittelstrass, D.,
Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L., de Boer, A.,
Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence Dating Data
Analysis. R package version 1.4.0. https://r-lum.github.io/Luminescence/
