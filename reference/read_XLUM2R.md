# Import XLUM files into R

Imports XLUM files produced into R.

## Usage

``` r
read_XLUM2R(
  file,
  import = TRUE,
  pattern = "\\.xlum",
  n_sequences = NULL,
  n_records = NULL,
  verify = TRUE,
  verbose = TRUE,
  txtProgressBar = TRUE
)
```

## Arguments

- file:

  [character](https://rdrr.io/r/base/character.html) or
  [list](https://rdrr.io/r/base/list.html) (**required**): name of one
  or multiple XLUM files (URLs are supported); it can be the path to a
  directory, in which case the function tries to detect and import all
  XLUM files found recursively from the given directory.

- import:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  whether to read and import the file content (`TRUE` by default). If
  set to `FALSE`, only the XLUM file structure is returned.

- pattern:

  [character](https://rdrr.io/r/base/character.html) (*with default*):
  regular expression pattern passed to
  [list.files](https://rdrr.io/r/base/list.files.html) to construct a
  list of files to read. This is used only when `file` is a path,
  otherwise it's ignored.

- n_sequences:

  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  number of sequences to be imported; by default all sequences are
  imported. It is ignored if `import = FALSE`.

- n_records:

  [numeric](https://rdrr.io/r/base/numeric.html) (*with default*):
  number of records to be imported; by default all records are imported.
  Note that since a single record can contain multiple curves (the
  common case for XSYG files), the `@records` slot in the object
  returned may hold more elements than specified in `n_records`. It is
  ignored if `import = FALSE`.

- verify:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  whether the file should be validated against the XLUM specification
  (`TRUE` by default).

- verbose:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  enable/disable output to the terminal.

- txtProgressBar:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  enable/disable the progress bar during import. Ignored if
  `verbose = FALSE`.

## Value

By default, an
[RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md)
object is returned. If `import = FALSE`, information on the sample and
the sequences stored in the XLUM file is returned as a data frame.

## Note

This function is in alpha status.

## Function version

0.1.0

## How to cite

Colombo, M., 2026. read_XLUM2R(): Import XLUM files into R. Function
version 0.1.0. In: Kreutzer, S., Burow, C., Dietze, M., Fuchs, M.C.,
Schmidt, C., Fischer, M., Friedrich, J., Mercier, N., Philippe, A.,
Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J., Galharret, J.,
Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A., 2026.
Luminescence: Comprehensive Luminescence Dating Data Analysis. R package
version 1.4.0. https://r-lum.github.io/Luminescence/

## References

Kreutzer, S., Grehl, S., Höhne, M., Simmank, O., Dornich, K., Adamiec,
G., Burow, C., Roberts, H. M., Duller, G. A. T., 2023. XLUM: an open
data format for exchange and long-term preservation of luminescence
data. Geochronology, 5, 271-284,
[doi:10.5194/gchron-5-271-2023](https://doi.org/10.5194/gchron-5-271-2023)

XLUM format specification,
<https://r-lum.github.io/xlum_specification/specification/>

## See also

[RLum.Analysis](https://r-lum.github.io/Luminescence/reference/RLum.Analysis-class.md),
[RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)

## Author

Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## Examples

``` r
file <- system.file("extdata/XLUM_file.xlum", package = "Luminescence")
xlum <- read_XLUM2R(file)
#> 
#> [read_XLUM2R()] Importing ...
#>  path:  /home/runner/work/_temp/Library/Luminescence/extdata
#>  file:  XLUM_file.xlum
#> 
  |                                                                            
  |                                                                      |   0%
  |                                                                            
  |======================================================================| 100%
#>   >> 1 of 1 sequence(s) loaded successfully
```
