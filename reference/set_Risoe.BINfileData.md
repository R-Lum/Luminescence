# General setter function for Risoe.BINfileData objects

Constructs an empty
[Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md)
object, which can then be filled with the supplied metadata and data.
Objects of this class are normally produced as output of
[read_BIN2R](https://r-lum.github.io/Luminescence/reference/read_BIN2R.md)
(with argument `fastForward = FALSE`); this constructor is intended for
internal use only.

## Usage

``` r
set_Risoe.BINfileData(
  METADATA = data.frame(),
  DATA = list(),
  .RESERVED = list()
)
```

## Arguments

- METADATA:

  [data.frame](https://rdrr.io/r/base/data.frame.html) (*with default*):
  metadata information for each curve.

- DATA:

  [list](https://rdrr.io/r/base/list.html) (*with default*): numeric
  vectors with the count data, one per row of `METADATA`.

- .RESERVED:

  [list](https://rdrr.io/r/base/list.html) (*with default*): list of
  undocumented raw values for internal use only.

## Value

A
[Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md)
object.

## Function version

0.1.0

## See also

[Risoe.BINfileData](https://r-lum.github.io/Luminescence/reference/Risoe.BINfileData-class.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. set_Risoe.BINfileData(): General setter function for
Risoe.BINfileData objects. Function version 0.1.0. In: Kreutzer, S.,
Burow, C., Dietze, M., Fuchs, M.C., Schmidt, C., Fischer, M., Friedrich,
J., Mercier, N., Philippe, A., Riedesel, S., Autzen, M., Mittelstrass,
D., Gray, H.J., Galharret, J., Colombo, M., Steinbuch, L., de Boer, A.,
Bluszcz, A., 2026. Luminescence: Comprehensive Luminescence Dating Data
Analysis. R package version 1.4.0. https://r-lum.github.io/Luminescence/

## Examples

``` r
## create an empty Risoe.BINfileData object
set_Risoe.BINfileData()
#> 
#> [Risoe.BINfileData object]
#> 
#>  >> This object is empty!<<
```
