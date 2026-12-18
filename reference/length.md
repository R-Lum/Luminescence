# Length of RLum-class and Risoe-class objects

Length of RLum-class and Risoe-class objects

## Usage

``` r
# S4 method for class 'RLum.Analysis'
length(x)

# S4 method for class 'RLum.Data.Curve'
length(x)

# S4 method for class 'RLum.Data.Image'
length(x)

# S4 method for class 'RLum.Data.Spectrum'
length(x)

# S4 method for class 'RLum.Results'
length(x)

# S4 method for class 'Risoe.BINfileData'
length(x)
```

## Arguments

- x:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  or
  [Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md)
  (**required**): S4 object.

## Value

- [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md):
  the number of records stored in the object.

&nbsp;

- [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md):
  the maximum time/temperature value of the curve (corresponding to the
  stimulation length).

&nbsp;

- [RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md):
  the number of frames stored in the object.

&nbsp;

- [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md):
  the maximum time/temperature value of the spectrum.

&nbsp;

- [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md):
  the number of data elements stored in the object.

&nbsp;

- [Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md):
  the number of curves stored in the object.

## Function version

0.1.0

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany)  
Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## How to cite

Kreutzer, S., Colombo, M., 2026. length(): Length of RLum-class and
Risoe-class objects. Function version 0.1.0. In: Kreutzer, S., Burow,
C., Dietze, M., Fuchs, M.C., Schmidt, C., Fischer, M., Friedrich, J.,
Mercier, N., Philippe, A., Riedesel, S., Autzen, M., Mittelstrass, D.,
Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L., de Boer, A.,
Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence Dating Data
Analysis. R package version 1.4.0. https://r-lum.github.io/Luminescence/
