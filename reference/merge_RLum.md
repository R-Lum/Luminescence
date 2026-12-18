# Merge RLum-class objects

The function merges
[RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
objects of the same class without modifying the original objects. Empty
list elements (`NULL`) are automatically removed from the input list.
The dispatch is based on the class of the input objects:

- [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md):
  when at least one input is an `RLum.Analysis` object, a single
  `RLum.Analysis` object is returned containing the supplied
  [RLum.Data](https://r-lum.github.io/Luminescence/reference/RLum.Data-class.md)
  objects and `RLum.Analysis` records, in the order given.

- [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
  and
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md):
  merging is done element-wise on the data values using one of several
  supported methods (see below).

- [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md):
  data elements are appended or combined depending on their type.

## Usage

``` r
merge_RLum(object, ..., .class)

# S4 method for class 'list,RLum.Analysis'
merge_RLum(object, .class)

# S4 method for class 'list,RLum.Data.Curve'
merge_RLum(
  object,
  merge.method = c("mean", "median", "sum", "sd", "var", "min", "max", "append", "-",
    "*", "/"),
  method.info = NULL,
  .class
)

# S4 method for class 'list,RLum.Data.Spectrum'
merge_RLum(
  object,
  merge.method = c("mean", "median", "sum", "sd", "var", "min", "max", "append", "-",
    "*", "/"),
  method.info = NULL,
  max.temp.diff = 0.1,
  .class
)

# S4 method for class 'list,ANY'
merge_RLum(object, ..., .class)

# S4 method for class 'list,RLum.Results'
merge_RLum(object, flatten = TRUE, .class)
```

## Arguments

- object:

  [list](https://rdrr.io/r/base/list.html) (**required**): list of
  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  objects to be merged. All elements must be of the same type, unless at
  least one
  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
  object is present, in which case also
  [RLum.Data](https://r-lum.github.io/Luminescence/reference/RLum.Data-class.md)
  can be provided.

- ...:

  currently not used.

- .class:

  Used internally for multiple dispatch, and ignored otherwise.

- merge.method:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  method for combining of the objects, e.g. `"mean"` (default),
  `"median"`, `"sum"`, see below for further information. Only used for
  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
  and
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
  objects.

- method.info:

  [numeric](https://rdrr.io/r/base/numeric.html) (*optional*): allows to
  specify how info elements of the input objects are combined, e.g. `1`
  keeps only the info elements from the first object, `2` keeps only
  those from the second object, etc. If set to `NULL` (default), all
  elements are combined. Only used for
  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
  and
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
  objects.

- max.temp.diff:

  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  maximum difference in the time/temperature values between the spectra
  to be merged: when differences exceed this threshold value, the
  merging occurs but a warning is raised. Only used for
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
  objects.

- flatten:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  whether list elements should be flattened before merging. Only used
  for
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  objects.

## Value

Returns an object of the same class as the input elements. If the
`object` list is empty or contains only one element, then `NULL` is
returned.

## Note

- For
  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
  objects, the information for the `protocol` slot is taken from the
  first
  [RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
  object in the input list.

- For
  [RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
  and
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
  objects, the information from the `recordType` slot is taken from the
  first object in the input list. The `curveType` slot is set to
  `"merged"`.

- For
  [RLum.Data.Image](https://r-lum.github.io/Luminescence/reference/RLum.Data.Image-class.md),
  no merging is supported.

- For
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  objects, the `originator` is taken from the first element and not
  reset to `"merge_RLum"`.

## Supported merge operations

The following values for the `merge.method` argument are supported when
merging
[RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
and
[RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
objects:

- `"mean"` (default): the mean over the count/cell values is calculated
  using [rowMeans](https://rdrr.io/r/base/colSums.html).

- `"median"`: the median over the count/cell values is calculated using
  [matrixStats::rowMedians](https://rdrr.io/pkg/matrixStats/man/rowMedians.html).

- `"sum"`: all count/cell values are summed up using
  [rowSums](https://rdrr.io/r/base/colSums.html).

- `"sd"`: the standard deviation over the count/cell values is
  calculated using
  [matrixStats::rowSds](https://rdrr.io/pkg/matrixStats/man/rowSds.html).

- `"var"`: the variance over the count/cell values is calculated using
  [matrixStats::rowVars](https://rdrr.io/pkg/matrixStats/man/rowVars.html).

- `"min"`: the min values from the count/cell values is calculated using
  [matrixStats::rowMins](https://rdrr.io/pkg/matrixStats/man/rowRanges.html).

- `"max"`: the max values from the count/cell values is calculated using
  [matrixStats::rowMaxs](https://rdrr.io/pkg/matrixStats/man/rowRanges.html).

- `"append"`: appends count/cell values of all objects to one combined
  data object. The channel width is automatically re-calculated, but
  requires a constant channel width of the original data. **Note:** For
  [RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
  objects, this method is only available when all objects have the same
  number of columns.

- `"-"`: the row sums of the last objects are subtracted from the first
  object.

- `"*"`: the row sums of the last objects are multiplied by the first
  object.

- `"/"`: values of the first object are divided by row sums of the last
  objects.

## S3 generic support

Merging of `RLum.Data.Curve` and `RLum.Data.Spectrum` objects can also
be performed via S3-generics: `+`, `-`, `/`, `*`.

## Function version

0.3.0

## See also

[RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md),
[RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md),
[RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md),
[RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany)  
Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## How to cite

Kreutzer, S., Colombo, M., 2026. merge_RLum(): Merge RLum-class objects.
Function version 0.3.0. In: Kreutzer, S., Burow, C., Dietze, M., Fuchs,
M.C., Schmidt, C., Fischer, M., Friedrich, J., Mercier, N., Philippe,
A., Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J., Galharret,
J., Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A., 2026.
Luminescence: Comprehensive Luminescence Dating Data Analysis. R package
version 1.4.0. https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.XSYG, envir = environment())
data(ExampleData.DeValues, envir = environment())
data(ExampleData.RLum.Analysis, envir = environment())

## extract the first and third TL curves
TL.curves  <- get_RLum(OSL.SARMeasurement$Sequence.Object,
                       recordType = "TL (UVVIS)")

## ---- RLum.Analysis ----
merged <- merge_RLum(list(TL.curves[[1]], IRSAR.RF.Data, IRSAR.RF.Data))

## ---- RLum.Data.Curve ----
## subtract the 1st curve from the 3rd
TL.merged <- merge_RLum(list(TL.curves[[3]], TL.curves[[1]]),
                        merge.method = "-")

## ---- RLum.Data.Spectrum ----
## sum two copies of the same spectrum
spectrum.merged <- merge_RLum(list(TL.Spectrum, TL.Spectrum),
                              merge.method = "sum")

## ---- RLum.Results ----
res <- calc_CentralDose(ExampleData.DeValues$CA1)
#> 
#>  [calc_CentralDose]
#> 
#> ----------- meta data ----------------
#>  n:                       62
#>  log:                     TRUE
#> ----------- dose estimate ------------
#>  abs. central dose:       65.71
#>  abs. SE:                 3.05
#>  rel. SE [%]:             4.65
#> ----------- overdispersion -----------
#>  abs. OD:                 22.79
#>  abs. SE:                 2.27
#>  OD [%]:                  34.69
#>  SE [%]:                  3.46
#> -------------------------------------
#> 

res.merged <- merge_RLum(list(res, res))
```
