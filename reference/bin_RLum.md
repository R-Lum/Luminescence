# Channel binning for RLum-class objects

The function aggregates adjacent channels of
[RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
objects.

## Usage

``` r
bin_RLum(object, ...)

# S4 method for class 'RLum.Data.Curve'
bin_RLum(object, bin_size = 2, ...)

# S4 method for class 'RLum.Data.Spectrum'
bin_RLum(object, bin_size.col = 1, bin_size.row = 1, ...)
```

## Arguments

- object:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  (**required**): S4 object of class `RLum`.

- ...:

  currently not used.

- bin_size:

  [integer](https://rdrr.io/r/base/integer.html) (*with default*):
  number of channels used for each bin, e.g. `bin_size = 2` means that
  two channels are binned.

- bin_size.col:

  [integer](https://rdrr.io/r/base/integer.html) (*with default*):
  number of channels used for each bin, e.g. `bin_size.col = 2` means
  that two channels are aggregated (by column).

- bin_size.row:

  [integer](https://rdrr.io/r/base/integer.html) (*with default*):
  number of channels used for each bin, e.g. `bin_size.row = 2` means
  that two channels are aggregated (by row).

## Value

An object of the same class as the input.

## Methods (by class)

- `bin_RLum(RLum.Data.Curve)`: Allows binning of `RLum.Data.Curve` data.

- `bin_RLum(RLum.Data.Spectrum)`: Allows binning of `RLum.Data.Spectrum`
  data. Count values and values on the x-axis are summed up; for
  wavelength/energy values, the mean is calculated.

## Note

Currently only objects of class
[RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md)
and
[RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)
are supported.

The bin-size values provided in input are not checked against the number
of available channels, and therefore very large values may produce a
single sum.

If no row or column names are present in an `RLum.Data.Spectrum` object,
arbitrary names will be assigned before proceeding.

## Function version

0.3.0

## See also

[RLum.Data.Curve](https://r-lum.github.io/Luminescence/reference/RLum.Data.Curve-class.md),
[RLum.Data.Spectrum](https://r-lum.github.io/Luminescence/reference/RLum.Data.Spectrum-class.md)

## Author

Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Kreutzer, S., 2026. bin_RLum(): Channel binning for RLum-class objects.
Function version 0.3.0. In: Kreutzer, S., Burow, C., Dietze, M., Fuchs,
M.C., Schmidt, C., Fischer, M., Friedrich, J., Mercier, N., Philippe,
A., Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J., Galharret,
J., Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A., 2026.
Luminescence: Comprehensive Luminescence Dating Data Analysis. R package
version 1.4.0. https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.CW_OSL_Curve, envir = environment())
data(ExampleData.XSYG, envir = environment())

## create RLum.Data.Curve object from this example
curve <- set_RLum(class = "RLum.Data.Curve",
                  recordType = "OSL",
                  data = as.matrix(ExampleData.CW_OSL_Curve))

## plot data without and with 2 and 4 channel binning
plot_RLum(curve)

plot_RLum(bin_RLum(curve, bin_size = 2))

plot_RLum(bin_RLum(curve, bin_size = 4))


## spectrum binning
plot_RLum(bin_RLum(TL.Spectrum, bin_size.col = 4), ylim = c(300, 450))

```
