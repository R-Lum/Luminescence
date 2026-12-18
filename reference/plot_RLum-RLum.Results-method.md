# Plot function for an `RLum.Results` S4 class object

The function provides a standardised plot output for data of an
`RLum.Results` S4 class object, redirecting to specialised functions if
necessary.

The function may produce multiple plots, in which case a file output is
recommended (e.g., [pdf](https://rdrr.io/r/grDevices/pdf.html)).

## Usage

``` r
# S4 method for class 'RLum.Results'
plot_RLum(object, single = TRUE, ...)
```

## Arguments

- object:

  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md)
  (**required**): S4 object of class
  [RLum.Results](https://r-lum.github.io/Luminescence/reference/RLum.Results-class.md).

- single:

  [logical](https://rdrr.io/r/base/logical.html) (*with default*):
  single plot output (`TRUE/FALSE`) to allow for plotting the results in
  as few plot windows as possible.

- ...:

  further arguments and graphical parameters will be passed to the
  `plot` function.

## Value

Produces multiple plots.

## Note

Not all arguments available for
[plot](https://rdrr.io/r/graphics/plot.default.html) will be passed!
Only plotting of `RLum.Results` objects are supported.

## Function version

0.3.0

## See also

[plot](https://rdrr.io/r/graphics/plot.default.html),
[plot_RLum](https://r-lum.github.io/Luminescence/reference/plot_RLum.md)

## Author

Christoph Burow, University of Cologne (Germany)  
Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation,
LIAG - Institute for Applied Geophysics (Germany) , RLum Developer Team

## How to cite

Burow, C., Kreutzer, S., 2026. plot_RLum,RLum.Results-method(): Plot
function for an RLum.Results S4 class object. Function version 0.3.0.
In: Kreutzer, S., Burow, C., Dietze, M., Fuchs, M.C., Schmidt, C.,
Fischer, M., Friedrich, J., Mercier, N., Philippe, A., Riedesel, S.,
Autzen, M., Mittelstrass, D., Gray, H.J., Galharret, J., Colombo, M.,
Steinbuch, L., de Boer, A., Bluszcz, A., 2026. Luminescence:
Comprehensive Luminescence Dating Data Analysis. R package version
1.4.0. https://r-lum.github.io/Luminescence/

## Examples

``` r
## load example data
data(ExampleData.DeValues, envir = environment())

## apply the un-logged minimum age model
mam <- calc_MinDose(data = ExampleData.DeValues$CA1, sigmab = 0.2,
                    log = FALSE, plot = FALSE)
#> 
#> ----------- Meta data -----------
#>   n par sigmab logged      Lmax     BIC
#>  62   3    0.2  FALSE -287.8879 595.057
#> 
#> --- Final parameter estimates ---
#>          gamma sigma   p0
#> Estimate 30.74 38.37 0.01
#> 
#> ------ Confidence intervals -----
#>       2.5 % 97.5 %
#> gamma 24.20  37.02
#> sigma 28.76  50.45
#> p0       NA   0.13
#> 
#> ------ De (asymmetric error) -----
#>     De lower upper
#>  30.74  24.2 37.02
#> 
#> ------ De (symmetric error) -----
#>     De error
#>  30.74  3.27
plot_RLum(mam)


## estimate the number of grains on an aliquot
grains <- calc_AliquotSize(grain.size = c(100, 150), sample.diameter = 1,
                           plot = FALSE, MC.iter = 100)
#> 
#>  [calc_AliquotSize]
#> 
#>  ---------------------------------------------------------
#>  mean grain size (microns)  : 125
#>  sample diameter (mm)       : 1
#>  packing density            : 0.65
#>  number of grains           : 42
#> 
#>  --------------- Monte Carlo Estimates -------------------
#>  number of iterations (n)     : 100
#>  median                       : 41
#>  mean                         : 48
#>  standard deviation (mean)    : 25
#>  standard error (mean)        : 2.5
#>  95% CI from t-test (mean)    : 43 - 53
#>  standard error from CI (mean): 2.5
#>  ---------------------------------------------------------
plot_RLum(grains)

```
