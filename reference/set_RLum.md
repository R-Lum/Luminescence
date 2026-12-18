# General setter function for RLum-class objects

The function creates objects of the given
[RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
class, with all mandatory slots filled with sensible default values.
Calling `set_RLum()` by hand is mainly useful for testing and for
prototyping new records.

## Usage

``` r
set_RLum(class, originator, .uid, .pid = NA_character_, ...)

# S4 method for class 'RLum.Analysis'
set_RLum(
  class,
  originator,
  .uid,
  .pid,
  protocol = NA_character_,
  records = list(),
  info = list()
)

# S4 method for class 'RLum.Data'
set_RLum(
  class,
  originator,
  .uid,
  .pid,
  recordType = NA_character_,
  curveType = NA_character_,
  data = matrix(0, nrow = 0, ncol = 2),
  info = list()
)

# S4 method for class 'RLum.Results'
set_RLum(class, originator, .uid, .pid, data = list(), info = list())
```

## Arguments

- class:

  [character](https://rdrr.io/r/base/character.html) (**required**):
  name of the S4 class to create, must correspond to one of the
  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  classes.

- originator:

  [character](https://rdrr.io/r/base/character.html) (*automatic*):
  contains the name of the calling function (the function that produces
  this object); can be set manually.

- .uid:

  [character](https://rdrr.io/r/base/character.html) (*automatic*):
  unique ID for this object, by default set using the internal C++
  function `create_UID`.

- .pid:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  option to provide a parent id for nesting at will.

- ...:

  further arguments passed to the specific class method.

- protocol:

  [character](https://rdrr.io/r/base/character.html) (*optional*):
  protocol type for analysis object, which may be used by subsequent
  analysis functions.

- records:

  [list](https://rdrr.io/r/base/list.html) (*optional*): list of
  [RLum.Data](https://r-lum.github.io/Luminescence/reference/RLum.Data-class.md)
  objects.

- info:

  [list](https://rdrr.io/r/base/list.html) (*optional*): a list
  containing additional info data for the object.

- recordType:

  [character](https://rdrr.io/r/base/character.html) (*optional*):
  record type (e.g., "OSL").

- curveType:

  [character](https://rdrr.io/r/base/character.html) (*optional*): curve
  type (e.g., "predefined" or "measured").

- data:

  [matrix](https://rdrr.io/r/base/matrix.html) or
  [array](https://rdrr.io/r/base/array.html) (*with default*): raw data
  to be stored in the object. If `data` is an `RLum.Data` object of the
  requested class, the new object is re-constructed from it. All slots
  are copied except `.uid`, `.pid` and `originator`. Any other argument
  supplied explicitly overrides the copied value.

## Value

An object of the specified
[RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
class.

## Methods (by class)

- `set_RLum(RLum.Analysis)`: Construction method for
  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
  objects.

- `set_RLum(RLum.Data)`: Construction method for
  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md),
  [RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md)
  and
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
  objects.

- `set_RLum(RLum.Results)`: Construction method for
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  objects.

## Function version

0.3.0

## See also

[RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md),
[RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md),
[RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md),
[RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md),
[RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. set_RLum(): General setter function for RLum-class
objects. Function version 0.3.0. In: Kreutzer, S., Burow, C., Dietze,
M., Fuchs, M.C., Schmidt, C., Fischer, M., Friedrich, J., Mercier, N.,
Philippe, A., Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J.,
Galharret, J., Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A.,
2026. Luminescence: Comprehensive Luminescence Dating Data Analysis. R
package version 1.4.0. https://r-lum.github.io/Luminescence/

## Examples

``` r
## produce empty objects from each class
set_RLum(class = "RLum.Data.Curve")
#> 
#>  [RLum.Data.Curve-class]
#>   recordType: NA
#>   curveType: NA
#>   measured values: 0
#>   .. range of x-values: Inf -Inf
#>   .. range of y-values: Inf -Inf 
#>   additional info elements: 0 
set_RLum(class = "RLum.Data.Image")
#> 
#>  [RLum.Data.Image-class]
#>   recordType: NA
#>   curveType: NA
#>   .. recorded frames: 0
#>   .. .. pixel per frame: 0
#>   .. .. x dimension [px]: 0
#>   .. .. y dimension [px]: 0
#>   .. .. full pixel value range:  Inf : -Inf
#>   additional info elements: 0
set_RLum(class = "RLum.Data.Spectrum")
#> 
#>  [RLum.Data.Spectrum-class]
#>   recordType: NA
#>   curveType: NA
#>   .. recorded frames: 0
#>   .. .. measured values per frame: 0
#>   .. .. range wavelength/pixel: Inf -Inf
#>   .. .. range time/temp.: Inf -Inf
#>   .. .. range count values: Inf -Inf
#>   additional info elements: 0
set_RLum(class = "RLum.Analysis")
#> 
#>  [RLum.Analysis-class]
#>   originator: eval()
#>   protocol: NA
#>   additional info elements:  0
#>   number of records: 0
#>   >> This is an empty object, which cannot be used for further analysis! <<
set_RLum(class = "RLum.Results")
#> 
#>  [RLum.Results-class]
#>   originator: eval()
#>   data: 0
#>       .. $ : list
#>   additional info elements:  0 

## produce a curve object with arbitrary curve values
object <- set_RLum(
class = "RLum.Data.Curve",
curveType = "arbitrary",
recordType = "OSL",
data = matrix(c(1:100, exp(-c(1:100))), ncol = 2))

## plot this curve object
plot_RLum(object)

```
