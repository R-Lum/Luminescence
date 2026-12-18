# Write an object into XLUM format

The function writes an object into XLUM format. No actual implementation
of this generic exists in `Luminescence`. An implementation for `RLum`
objects and lists is provided by the `xlum` package.

## Usage

``` r
write_RLum2XLUM(object, file, ...)
```

## Arguments

- object:

  [RLum](https://r-lum.github.io/Luminescence/reference/RLum-class.md)
  or [list](https://rdrr.io/r/base/list.html) (**required**): S4 object
  of class `RLum` or a list of such objects.

- file:

  [character](https://rdrr.io/r/base/character.html) (**required**):
  file name and path of the output file.

- ...:

  further arguments passed to the specific class method.

## Value

Nothing, the function is called for its side effects.

## Function version

0.1.0

## See also

[read_XLUM2R](https://r-lum.github.io/Luminescence/reference/read_XLUM2R.md)

## Author

Marco Colombo, Institute of Geography, Heidelberg University (Germany)  
, RLum Developer Team

## How to cite

Colombo, M., 2026. write_RLum2XLUM(): Write an object into XLUM format.
Function version 0.1.0. In: Kreutzer, S., Burow, C., Dietze, M., Fuchs,
M.C., Schmidt, C., Fischer, M., Friedrich, J., Mercier, N., Philippe,
A., Riedesel, S., Autzen, M., Mittelstrass, D., Gray, H.J., Galharret,
J., Colombo, M., Steinbuch, L., de Boer, A., Bluszcz, A., 2026.
Luminescence: Comprehensive Luminescence Dating Data Analysis. R package
version 1.4.0. https://r-lum.github.io/Luminescence/
