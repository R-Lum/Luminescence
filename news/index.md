# Changelog

## Changes in version 1.4.0 (2026-12-18)

See also the [write-up for Luminescence v1.4.0 on the REPLAY
website](https://replay.geog.uni-heidelberg.de/post/2026/12/luminescence-release-1.4.0/).

**This version requires R \>=4.5.0**

### Breaking changes

The following S3 methods (deprecated in v1.3.1) have been removed
([\#1694](https://github.com/R-Lum/Luminescence/issues/1694)):

- `as.data.frame.RLum.Data.*` (use
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  instead)
- `as.list.RLum.*` (use [`as.list()`](https://rdrr.io/r/base/list.html)
  instead)
- `as.matrix.RLum.Data.*` (use
  [`as.matrix()`](https://rdrr.io/r/base/matrix.html) instead)
- `dim.RLum.Data.*` (use [`dim()`](https://rdrr.io/r/base/dim.html)
  instead)
- `hist.RLum.*` (use
  [`hist()`](https://r-lum.github.io/Luminescence/reference/hist.md)
  instead)
- `length.RLum.*`, `length.Risoe.BINfileData`, `length_RLum` (use
  [`length()`](https://r-lum.github.io/Luminescence/reference/length.md)
  instead)
- `merge_RLum.*` (use
  [`merge_RLum()`](https://r-lum.github.io/Luminescence/reference/merge_RLum.md)
  instead)
- `names.RLum.*`, `names.Risoe.BINfileData`, `names_RLum` (use
  [`names()`](https://r-lum.github.io/Luminescence/reference/names.md)
  instead)
- `plot.RLum.*` (use
  [`plot_RLum()`](https://r-lum.github.io/Luminescence/reference/plot_RLum.md)
  instead)
- `summary.RLum.*` (use
  [`summary()`](https://r-lum.github.io/Luminescence/reference/summary.md)
  instead)

The following functions are no longer exported, but their functionality
can be accessed via the
[`plot_RLum()`](https://r-lum.github.io/Luminescence/reference/plot_RLum.md)
generic ([\#1775](https://github.com/R-Lum/Luminescence/issues/1775)):

- [`plot_RLum.Analysis()`](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Analysis-method.md)
- `plot_RLum.Data.Curve()`
- `plot_RLum.Data.Image()`
- `plot_RLum.Data.Spectrum()`
- `plot_RLum.Results()`

The following functions are no longer exported, but their functionality
can be accessed via the new
[`bin_RLum()`](https://r-lum.github.io/Luminescence/reference/bin_RLum.md)
generic ([\#1782](https://github.com/R-Lum/Luminescence/issues/1782)):

- `bin()`
- `bin.RLum.Data.Curve()`
- `bin.RLum.Data.Spectrum()`
- `bin_RLum.Data()`

Function arguments deprecated in v1.2.0 will now produce a deprecation
error instead of a warning
([\#1854](https://github.com/R-Lum/Luminescence/issues/1854)).

### New functions

- [`read_XLUM2R()`](https://r-lum.github.io/Luminescence/reference/read_XLUM2R.md)
  is a new function for importing files in XLUM format. The function is
  currently in alpha state, as it still needs to undergo further testing
  to ensure correctness for all inputs. More functionality regarding
  XLUM is implemented in the `xlum` package, available on CRAN
  ([\#1710](https://github.com/R-Lum/Luminescence/issues/1710)).

- [`write_RLum2XLUM()`](https://r-lum.github.io/Luminescence/reference/write_RLum2XLUM.md)
  is a new generic function. No methods for this generic are currently
  implemented in `Luminescence`, but they will be provided by a future
  release of the `xlum` package
  ([\#1828](https://github.com/R-Lum/Luminescence/issues/1828)).

### Bugfixes and changes

#### `analyse_FadingMeasurement()`

- The upper bound returned in the `T_0.5_PREDICTED.UPPER` column of the
  `fading_results` data frame is now correct, instead of being a copy of
  the lower bound
  ([\#1892](https://github.com/R-Lum/Luminescence/issues/1892)).

- The function no longer crashes when the time since irradiation column
  contains a 0, but fails gracefully returning `NA` values in the result
  data frame
  ([\#1894](https://github.com/R-Lum/Luminescence/issues/1894)).

#### `analyse_IRSAR.RF()`

- Fit models with
  [`minpack.lm::nlsLM()`](https://rdrr.io/pkg/minpack.lm/man/nlsLM.html)
  instead of using [`nls()`](https://rdrr.io/r/stats/nls.html) and the
  `port` algorithm. This should have no user-visible effects, other than
  better and more reliable fitting when `method = "FIT"` is chosen
  ([\#1748](https://github.com/R-Lum/Luminescence/issues/1748)).

- The function validates more strictly the `vslide_range` option. As a
  result, assigning more than two values will now produce an error
  instead of a warning
  ([\#1794](https://github.com/R-Lum/Luminescence/issues/1794)).

- The `test_parameters` argument no longer causes a crash when `object`
  is a list
  ([\#1796](https://github.com/R-Lum/Luminescence/issues/1796)).

- When the `curves_bounds` threshold was exceeded with `method = "FIT"`,
  `DE.STATUS` was previously set either to “VALUE OUT OF BOUNDS” or
  “FAILED” depending on whether the plot was generated or not. Now it is
  consistently set to “FAILED” in such cases
  ([\#1802](https://github.com/R-Lum/Luminescence/issues/1802)).

#### `analyse_pIRIRSequence()`

- The recuperation rate points were incorrectly drawn in the “Rejection
  criteria” panel
  ([\#1876](https://github.com/R-Lum/Luminescence/issues/1876)).

#### `analyse_SAR.CWOSL()`

- The `plot_onePage` argument now defaults to `TRUE` as this turned out
  to be a more meaningful default value than `FALSE`.

- Setting any of the rejection criteria to `NULL` no longer causes a
  crash, but is equivalent to setting them to `NA`, that is they are
  calculated but not considered in the rejection status
  ([\#1883](https://github.com/R-Lum/Luminescence/issues/1883)).

#### `as.data.frame()`

- The function no longer crashes when called on an empty
  `Risoe.BINfileData` object
  ([\#1789](https://github.com/R-Lum/Luminescence/issues/1789)).

#### `bin_RLum()`

- The function no longer throws an error when applied to an empty
  `RLum.Data.Spectrum` object, but returns the object itself. This
  uniforms the behaviour to the one used when handling `RLum.Data.Curve`
  objects.

- The function no longer crashes on an `RLum.Data.Spectrum` object with
  no row or column names, but assigns arbitrary names before proceeding
  ([\#1798](https://github.com/R-Lum/Luminescence/issues/1798)).

#### `calc_FastRatio()`

- The function no longer crashes when a data frame with more than two
  columns is provided as input object and `plot = TRUE`
  ([\#1808](https://github.com/R-Lum/Luminescence/issues/1808)).

- The function now emits a clearer warning message when the counts are
  not decreasing
  ([\#1885](https://github.com/R-Lum/Luminescence/issues/1885)).

#### `calc_gSGC()`

- The `gSGC.parameters` argument is validated to check that all expected
  parameters are provided
  ([\#1863](https://github.com/R-Lum/Luminescence/issues/1863)).

- The function no longer uses a hardcoded value for the
  [`uniroot()`](https://rdrr.io/r/stats/uniroot.html) search interval,
  but takes the range defined for the chosen `gSGC.type` or provided via
  `gSGC.parameters`
  ([\#1865](https://github.com/R-Lum/Luminescence/issues/1865)).

#### `calc_gSGC_feldspar()`

- The `gSGC.parameters` argument is validated to check that all expected
  parameters are provided
  ([\#1863](https://github.com/R-Lum/Luminescence/issues/1863)).

- The function now reads the `D2` and `D2_err` set via `gSGC.parameters`
  as expected
  ([\#1867](https://github.com/R-Lum/Luminescence/issues/1867)).

#### `calc_Huntley2006()`

- The function used to start a parallel cluster also when only one core
  was used (which is the default), which incurred an unnecessary cost.
  Now this is started only when multiple cores are requested, thus
  bringing a small speedup in the default case
  ([\#1841](https://github.com/R-Lum/Luminescence/issues/1841)).

- The function no longer crashes when
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md)
  fails with an error
  ([\#1848](https://github.com/R-Lum/Luminescence/issues/1848)).

#### `calc_OSLLxTxRatio()`

- The `@info` slot is now populated correctly also in alternate mode,
  instead of being appended to the `@data` slot
  ([\#1878](https://github.com/R-Lum/Luminescence/issues/1878)).

#### `extract_IrradiationTimes()`

- The function correctly ignores the `file.BINX` argument instead of
  crashing when the input is an `RLum.Analysis` object
  ([\#1874](https://github.com/R-Lum/Luminescence/issues/1874)).

#### `fit_DoseResponseCurve()`

- The new `fit.IndexRegPoints` replaces both `fit.NumberRegPoints` and
  `fit.NumberRegPointsReal`. This accepts the indices of the
  regeneration points to be used in fitting, thus providing a quick way
  to check for the impact of additional regeneration points. The older
  arguments will raise a deprecation warning and will be ignored
  ([\#1762](https://github.com/R-Lum/Luminescence/issues/1762)).

- The progress bar during the Monte Carlo iteration is now shown for all
  fit methods, while before it only appear for `"QDR"`, `"SSE+LIN"` and
  `"DSE"`. To disable it, set `txtProgressBar = FALSE`
  ([\#1791](https://github.com/R-Lum/Luminescence/issues/1791)).

- Method `DSE` returned spurious `D01` and `D02` values when the fit
  failed ([\#1800](https://github.com/R-Lum/Luminescence/issues/1800)).

- The Monte Carlo samples were previously generated by drawing 10,000
  normal values and then resampling with replacement to produce `n.MC`
  points. This was unnecessary and artificially limited the number of
  distinct samples to 10,000 when `n.MC > 10000`. Now `n.MC` random
  points are drawn directly. Note that since the random number stream is
  used differently, results produced with a fixed seed will not be
  identical to those from earlier versions
  ([\#1840](https://github.com/R-Lum/Luminescence/issues/1840)).

#### `fit_SurfaceExposure()`

- The function handled incorrectly the optional error column when the
  input is provided as list (to activate the global fit), causing the
  model not to fit if a column of errors was provided in the input data
  frames ([\#1872](https://github.com/R-Lum/Luminescence/issues/1872)).

#### `get_RLum()`

- When applied to a list with a `class` argument matching none of the
  list elements, the `class` filter was silently ignored. The filter is
  now always applied, so such a call returns an empty list instead of
  the unfiltered contents
  ([\#1778](https://github.com/R-Lum/Luminescence/issues/1778)).

#### `import_Data()`

- The `verbose` argument was not respected, and all output was
  suppressed independently of its setting. This was a regression
  introduced in v1.2.0
  ([\#1816](https://github.com/R-Lum/Luminescence/issues/1816)).

#### `merge_RLum()`

- The function no longer crashes when attempting to merge an empty
  `RLum.Data.Spectrum` object
  ([\#1771](https://github.com/R-Lum/Luminescence/issues/1771)).

- The function is now implemented as an S4 generic that allows automatic
  dispatch according to the type of elements being merged. This means
  that external packages can now fully overload it for their own classes
  ([\#1769](https://github.com/R-Lum/Luminescence/issues/1769)).

- Merging of more than two `RLum.Data.Spectrum` objects produced an
  incorrect result when `merge.method` was one of `-`, `*` or `/`
  ([\#1773](https://github.com/R-Lum/Luminescence/issues/1773)).

- The function no longer raises a warning when the list of objects to
  merge is empty or contains only one element. In such cases, a `NULL`
  is returned (this is unchanged from before) and a simple message is
  printed ([\#1810](https://github.com/R-Lum/Luminescence/issues/1810)).

#### `plot_AbanicoPlot()`

- Improve validation of the `polygon.col` and `grid.col` arguments to
  avoid crashes. Note that setting them to `"none"` is no longer
  supported, and they should instead be set to `NA` to disable those
  plot elements
  ([\#1859](https://github.com/R-Lum/Luminescence/issues/1859)).

#### `plot_DoseResponseCurve()`

- The presence of a repeated zero-dose point caused the plot not to
  print the last dose point in `mode = "alternate"`. This was a
  regression partially introduced in v1.0.0
  ([\#1762](https://github.com/R-Lum/Luminescence/issues/1762)).

- Repeated regenerated points were plotted twice: once as a normal dose
  (full circle), then as a repeated dose (triangle). Also repeated
  zero-dose points were overplotted with two different symbols. Now each
  point appears only once in the plot: only the first zero-dose point is
  plotted as a reg 0 point (empty circle if `mode == "interpolation"`),
  repeated points (zero-dose or not) are plotted only as a repeated
  point (triangle), while the rest are considered regenerated dose
  points ([\#1766](https://github.com/R-Lum/Luminescence/issues/1766)).

- The function better validates the `log` argument, and silently ignores
  any values other that `"x"` and `"y"`
  ([\#1844](https://github.com/R-Lum/Luminescence/issues/1844)).

- The computation of the x-axis limits now includes the calculated De,
  so it will no longer be clipped when the De greatly exceeds the
  largest regenerated dose
  ([\#1887](https://github.com/R-Lum/Luminescence/issues/1887)).

- The computation of the y-axis limit now tries harder not to clip the
  error bars
  ([\#1890](https://github.com/R-Lum/Luminescence/issues/1890)).

#### `plot_DRTResults()`

- When `preheat` values were provided in combination with
  `boxplot = TRUE`, the x-axis showed out of order ticks if the preheat
  values were unordered
  ([\#1804](https://github.com/R-Lum/Luminescence/issues/1804)).

- The `summary` argument was not respected when `preheat` values were
  provided and `boxplot = FALSE`
  ([\#1806](https://github.com/R-Lum/Luminescence/issues/1806)).

#### `plot_RadialPlot()`

- Improve validation of the `bar.col` and `grid.col` arguments to avoid
  crashes. Note that setting them to `"none"` is no longer supported,
  and they should instead be set to `NA` to disable those plot elements
  ([\#1859](https://github.com/R-Lum/Luminescence/issues/1859)).

#### `plot_RLum()`

- The function is now implemented as an S4 generic that allows automatic
  dispatch according to the type of elements being plotted. This means
  that external packages can now fully overload it for their own classes
  ([\#1775](https://github.com/R-Lum/Luminescence/issues/1775)).

#### `plot_RLum.Analysis()`

- Using the `sub_title` graphical parameter (accepted via …) will raise
  a deprecation warning and be ignored; the more standard `sub`
  parameter should be used instead. As a consequence, the `subset`
  argument must be spelled out in full and can no longer be abbreviated
  to `sub` or anything else
  ([\#1776](https://github.com/R-Lum/Luminescence/issues/1776)).

#### `plot_RLum.Data.Image()`

- The function better documents and validates the `zlim_image` and
  `stretch` arguments
  ([\#1880](https://github.com/R-Lum/Luminescence/issues/1880)).

#### `plot_RLum.Data.Spectrum()`

- The function could not plot objects containing only integer counts in
  the spectrum due to overly-stringent validation
  ([\#1780](https://github.com/R-Lum/Luminescence/issues/1780)).

#### `read_BIN2R()`

- The `pattern` argument is now validated to be a single string to avoid
  the [`dir()`](https://rdrr.io/r/base/list.files.html) behaviour of
  silently ignoring all but the first pattern
  ([\#1751](https://github.com/R-Lum/Luminescence/issues/1751)).

- The `pattern` argument is no longer ignored when `file` contains more
  than one input files or directories
  ([\#1753](https://github.com/R-Lum/Luminescence/issues/1753)).

- The function could get trapped in an infinite loop if any records
  declares to have size 0
  ([\#1759](https://github.com/R-Lum/Luminescence/issues/1759)).

- If `position` was specified but not all the provided positions were
  present in the file, then all curves were returned instead of only
  those with matching positions. Now `position` is always respected,
  even when no positions match, in which case an empty object is
  returned ([\#1784](https://github.com/R-Lum/Luminescence/issues/1784);
  thanks to Annette Kadereit for reporting).

- The `keep.empty` and `fastForward` arguments were previously not
  respected when an empty object was produced (for example, when
  selecting positions not present in the BIN file), and an empty
  `Risoe.BINfileData` object was always returned. Now an empty result is
  handled consistently with a regular import: `keep.empty = FALSE`
  returns `NULL`, and `fastForward = TRUE` returns a list with an empty
  `RLum.Analysis` object
  ([\#1792](https://github.com/R-Lum/Luminescence/issues/1792); thanks
  to Annette Kadereit for reporting).

- The default value for the `fastForward` argument has been changed to
  `TRUE`. While technically a breaking change, we expect this not to
  cause any major problems, as in order to run any analysis function, it
  is expected to have converted the data into a list of `RLum.Analysis`
  objects, which is what the `fastForward` argument does
  ([\#1829](https://github.com/R-Lum/Luminescence/issues/1829)).

#### `read_SPE2R()`

- The objects produced by the function will now contain `recordType` set
  to `custom (NA)` instead of `Spectrum` or `Image` to better conform to
  the values allowed by the XLUM specification
  ([\#1837](https://github.com/R-Lum/Luminescence/issues/1837)).

#### `read_XSYG2R()`

- The `pattern` argument is now validated to be a single string to avoid
  the [`dir()`](https://rdrr.io/r/base/list.files.html) behaviour of
  silently ignoring all but the first pattern
  ([\#1751](https://github.com/R-Lum/Luminescence/issues/1751)).

- The `pattern` argument is no longer ignored when `file` contains more
  than one input files or directories
  ([\#1753](https://github.com/R-Lum/Luminescence/issues/1753)).

- The `auto_linearity_correction` was not correctly applied when the
  input was a list of XSYG files
  ([\#1812](https://github.com/R-Lum/Luminescence/issues/1812)).

- The function no longer crashes on files containing a completely empty
  `<Curve>`, `<Record>` or `<Sample>` node
  ([\#1818](https://github.com/R-Lum/Luminescence/issues/1818),
  [\#1821](https://github.com/R-Lum/Luminescence/issues/1821),
  [\#1825](https://github.com/R-Lum/Luminescence/issues/1825)).

- The `n_records` argument has been renamed to `n_sequences` for
  clarity, as it operates at the sequence rather than at the record
  level ([\#1820](https://github.com/R-Lum/Luminescence/issues/1820)).

- The default value for the `fastForward` argument has been changed to
  `TRUE`. While technically a breaking change, we expect this not to
  cause any major problems, as in order to run any analysis function, it
  is expected to have converted the data into a list of `RLum.Analysis`
  objects, which is what the `fastForward` argument does
  ([\#1829](https://github.com/R-Lum/Luminescence/issues/1829)).

- When `import = FALSE`, now the function always returns a data frame
  with information on the XSYG file and the sequence stored in it,
  independently of the setting of the `fastForward` argument
  ([\#1833](https://github.com/R-Lum/Luminescence/issues/1833)).

#### `set_RLum()`

- When the function is used to extend an existing `RLum.Analysis`
  object, the `.pid` slot is now correctly inherited from the source
  object if not provided explicitly
  ([\#1814](https://github.com/R-Lum/Luminescence/issues/1814)).

- When the function is used to create `RLum.Data.Curve`,
  `RLum.Data.Image` or `RLum.Data.Spectrum` objects, the `recordType`
  slot is set to `NA_character_`, unless specified otherwise.
  `RLum.Data` objects converted from matrix or array are given
  `recordType = "custom (NA)"`. This was done so that the first term
  matches one of the valid values for this attribute as specified in the
  XLUM specification
  ([\#1837](https://github.com/R-Lum/Luminescence/issues/1837)).

- When the function creates an empty object of one of the `RLum.Data`
  classes, the `@data` slot is now a matrix (or an array) with zero
  rows, instead of having a row of zeros (as was the case for
  `RLum.Data.Curve`) or containing a single `NA` value (for
  `RLum.Data.Image` and `RLum.Data.Spectrum`). This is mainly an
  internal change that shouldn’t affect end users
  ([\#1853](https://github.com/R-Lum/Luminescence/issues/1853)).

### Other changes

- The `recordType` in `ExampleData.RLum.Data.Image` has been updated to
  be `RF (camera)` instead of `Image`. This was done so that converting
  the object into XLUM format doesn’t cause unnecessary failures
  ([\#1837](https://github.com/R-Lum/Luminescence/issues/1837)).

------------------------------------------------------------------------

## Changes in version 1.3.1 (2026-09-18)

CRAN release: 2026-09-18

See also the [write-up for Luminescence v1.3.1 on the REPLAY
website](https://replay.geog.uni-heidelberg.de/post/2026/09/luminescence-release-1.3.1/).

### Bugfixes and changes

- Support for the `na.rm` argument has been removed from the following
  functions as it was not working:

  - [`plot_AbanicoPlot()`](https://r-lum.github.io/Luminescence/reference/plot_AbanicoPlot.md)
  - [`plot_Histogram()`](https://r-lum.github.io/Luminescence/reference/plot_Histogram.md)
  - [`plot_KDE()`](https://r-lum.github.io/Luminescence/reference/plot_KDE.md)
  - [`plot_RadialPlot()`](https://r-lum.github.io/Luminescence/reference/plot_RadialPlot.md)
  - [`plot_ViolinPlot()`](https://r-lum.github.io/Luminescence/reference/plot_ViolinPlot.md)

  If set, the argument will be silently ignored
  ([\#1692](https://github.com/R-Lum/Luminescence/issues/1692)).

- Support for the `pt.cex` parameter to control the size of points
  independently of `cex` has been added to the following functions
  ([\#1720](https://github.com/R-Lum/Luminescence/issues/1720)):

  - [`analyse_Al2O3C_CrossTalk()`](https://r-lum.github.io/Luminescence/reference/analyse_Al2O3C_CrossTalk.md)
  - [`analyse_Al2O3C_ITC()`](https://r-lum.github.io/Luminescence/reference/analyse_Al2O3C_ITC.md)
  - [`analyse_FadingMeasurement()`](https://r-lum.github.io/Luminescence/reference/analyse_FadingMeasurement.md)
  - [`analyse_IRSAR.RF()`](https://r-lum.github.io/Luminescence/reference/analyse_IRSAR.RF.md)
  - [`plot_AbanicoPlot()`](https://r-lum.github.io/Luminescence/reference/plot_AbanicoPlot.md)
  - [`plot_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/plot_DoseResponseCurve.md)
  - [`plot_DRCSummary()`](https://r-lum.github.io/Luminescence/reference/plot_DRCSummary.md)
  - [`plot_DRTResults()`](https://r-lum.github.io/Luminescence/reference/plot_DRTResults.md)
  - [`plot_Histogram()`](https://r-lum.github.io/Luminescence/reference/plot_Histogram.md)
  - [`plot_KDE()`](https://r-lum.github.io/Luminescence/reference/plot_KDE.md)
  - [`plot_RadialPlot()`](https://r-lum.github.io/Luminescence/reference/plot_RadialPlot.md)

- We are in the process of streamlining the set of S3 methods that we
  export. This will not bring any loss of functionality, but will reduce
  some redundancy in the internal code. We don’t think that there are
  active users of these specific functions and, in most cases, these are
  of interest only to package developers. Therefore, the following S3
  methods are deprecated and will be removed in v1.4.0
  ([\#1694](https://github.com/R-Lum/Luminescence/issues/1694)).

  | Deprecated | Replacement |
  |----|----|
  | `as.data.frame.RLum.Data.*` | [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) |
  | `as.list.RLum.*` | [`as.list()`](https://rdrr.io/r/base/list.html) |
  | `as.matrix.RLum.Data.*` | [`as.matrix()`](https://rdrr.io/r/base/matrix.html) |
  | `dim.RLum.Data.*` | [`dim()`](https://rdrr.io/r/base/dim.html) |
  | `hist.RLum.*` | [`hist()`](https://r-lum.github.io/Luminescence/reference/hist.md) |
  | `length_RLum`, `length.RLum.*` | [`length()`](https://r-lum.github.io/Luminescence/reference/length.md) |
  | `merge_RLum.*`, `merge.RLum.*` | [`merge_RLum()`](https://r-lum.github.io/Luminescence/reference/merge_RLum.md) |
  | `names_RLum`, `names.RLum.*` | [`names()`](https://r-lum.github.io/Luminescence/reference/names.md) |
  | `plot.RLum.*` | [`plot()`](https://rdrr.io/r/graphics/plot.default.html) |
  | `summary.RLum.Data.*` | [`summary()`](https://r-lum.github.io/Luminescence/reference/summary.md) |

- The Monte Carlo error in
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md)
  was slightly overestimated when any MC model failed to fit. As a way
  to establish whether an analysis run with `Luminescence <= 1.3.0` is
  affected by this issue, you can count the number of failed MC runs in
  the `results` object by running `sum(is.na(results$De.MC))`. A value
  greater than 0 means that the error estimation is affected;
  quantifying by how much is not possible without rerunning the analysis
  with v1.3.1, but the size of the effect grows with the proportion of
  failed runs (`sum(is.na(results$De.MC)) / length(results$De.MC)`), and
  in non-pathological cases it should be very small
  ([\#1730](https://github.com/R-Lum/Luminescence/issues/1730)).

#### `analyse_Al2O3C_Measurement()`

- The function now better validates the `dose_points` argument so that
  it no longer generates an incorrect data frame if the argument is
  provided as a list when the main input is a non-list object
  ([\#1640](https://github.com/R-Lum/Luminescence/issues/1640)).

#### `analyse_IRSAR.RF()`

- The colour of the regeneration points was changed to black to
  guarantee greater contrast against the natural points. This should
  improve readability for people with red-green colour blindness and for
  black-and-white printing. Moreover, point colours can now be freely
  customised via the new `col_nat` and `col_reg` parameters
  ([\#1654](https://github.com/R-Lum/Luminescence/issues/1654); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

- The plot is no longer constrained to keep a fixed aspect ratio, so
  that it can occupy more of the available space
  ([\#1654](https://github.com/R-Lum/Luminescence/issues/1654); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

- The default x-axis label was changed from `"Time"` to
  `"Irradiation time"`,
  ([\#1654](https://github.com/R-Lum/Luminescence/issues/1654); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

- The y-axis no longer enforces the labels to be in scientific format.
  The previous behaviour can be restored by setting
  `yaxis_scientific = TRUE`
  ([\#1665](https://github.com/R-Lum/Luminescence/issues/1665)).

- The `cores` argument no longer accepts `"auto"` as valid input: the
  same functionality (using all but two of the available cores) can now
  be achieved by setting `cores = NULL`
  ([\#1668](https://github.com/R-Lum/Luminescence/issues/1668)).

- A warning message shown in case of failure of the test parameters has
  been improved to avoid reporting a spurious `NA`
  ([\#1715](https://github.com/R-Lum/Luminescence/issues/1715)).

- The function used to crash during plotting if any the extremes of the
  confidence interval built around the De value was computed as `NaN`.
  This was a very old (and presumably extremely rare) crash that
  affected only `method = "FIT"`
  ([\#1744](https://github.com/R-Lum/Luminescence/issues/1744)).

#### `analyse_pIRIRSequence()`

- The function no longer crashes when presented with an empty
  `RLum.Analysis` object
  ([\#1725](https://github.com/R-Lum/Luminescence/issues/1725); thanks
  to Annette Kadereit for reporting).

- The check on the window size now occurs also if
  `plot_singlePanels = TRUE`. This avoids hard failures on Linux when
  both `plot_singlePanels` and `plot_onePage` are set to `TRUE` and the
  window size is too small; on Windows, it seems that instead of a hard
  error, the function would silently stop working with those settings
  ([\#1734](https://github.com/R-Lum/Luminescence/issues/1734); thanks
  to Annette Kadereit for reporting).

#### `analyse_SAR.CWOSL()`

- The ordering of columns in the `$data` field of the result object was
  different from expected when
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md)
  returned `NULL`, which meant that merging the results from multiple
  aliquots would fail if any such result was present. This was a
  regression introduced in v1.1.1
  ([\#1623](https://github.com/R-Lum/Luminescence/issues/1623)).

- The `POS` and `GRAIN` columns in the `$data` field of the result
  object are now correctly populated also for XSYG files, instead of
  being set to `NA`. This was a regression introduced in v1.1.2
  ([\#1625](https://github.com/R-Lum/Luminescence/issues/1625)).

- It is now possible to set `recuperation_reference = "Rmax"` to select
  the point with highest dose as reference in the calculation of the
  recuperation rate
  ([\#1740](https://github.com/R-Lum/Luminescence/issues/1740); thanks
  to Annette Kadereit for reporting).

#### `analyse_SAR.NCF()`

- The `object` argument is now better validated
  ([\#1657](https://github.com/R-Lum/Luminescence/issues/1657),
  [\#1732](https://github.com/R-Lum/Luminescence/issues/1732)).

#### `analyse_SAR.TL()`

- The function no longer crashes if the input object contains no TL
  curves ([\#1732](https://github.com/R-Lum/Luminescence/issues/1732)).

#### `calc_CentralDose()`

- The function no longer crashes when the De values are identical and
  `log = FALSE`
  ([\#1628](https://github.com/R-Lum/Luminescence/issues/1628)).

- The removal of missing values now happens only after restricting the
  input to the first two columns, so `NA` values in unrelated columns no
  longer affect the operation of the function
  ([\#1653](https://github.com/R-Lum/Luminescence/issues/1653); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

#### `calc_FastRatio()`

- Some code that adjusted the `Ch_L3` setting has been removed because
  it had become largely superfluous since v0.9.25. Users should see no
  impact, except in the unlikely case when both elements of `Ch_L3` are
  set to the last channel. In that case, the computation will now
  respect the user input instead of automatically moving the start of
  `Ch_L3` back by 5 channels. That behaviour was an undocumented
  leftover from when user inputs were not validated
  ([\#1682](https://github.com/R-Lum/Luminescence/issues/1682)).

- The number of background channels was counted as one fewer than the
  number used, causing the computed errors to be marginally larger than
  expected. This error has been present since 2016, and its impact on
  the results produced depends on the number of background channels
  used, with the inflation of errors decreasing as the size of the
  background region grows
  ([\#1684](https://github.com/R-Lum/Luminescence/issues/1684)).

#### `calc_FuchsLang2001()`

- The function now returns an error if `startDeValue` exceeds the number
  of rows in the input data set, instead of returning only `NA`s in the
  result table
  ([\#1645](https://github.com/R-Lum/Luminescence/issues/1645)).

#### `calc_Huntley2006()`

- The `cores` argument now can be set to `NULL` to use all but two of
  the available cores
  ([\#1668](https://github.com/R-Lum/Luminescence/issues/1668)).

- The function no longer crashes when plotting in extrapolation mode if
  both `De.measured` and `De.measured.error` are 0
  ([\#1672](https://github.com/R-Lum/Luminescence/issues/1672)).

#### `calc_MaxDose()`

- The function is now documented alongside
  [`calc_MinDose()`](https://r-lum.github.io/Luminescence/reference/calc_MinDose.md)
  ([\#1674](https://github.com/R-Lum/Luminescence/issues/1674)).

#### `calc_MinDose()`

- The removal of missing values now happens only after restricting the
  input to the first two columns, so `NA` values in unrelated columns no
  longer affect the operation of the function
  ([\#1659](https://github.com/R-Lum/Luminescence/issues/1659)).

- The `multicore` argument has been deprecated and is no longer
  functional. Its functionality has been replaced by the `cores`
  argument, which can be set to either a numeric value or to `NULL` to
  use all but two of the available cores
  ([\#1668](https://github.com/R-Lum/Luminescence/issues/1668)).

- The function now validates that the initial parameter values supplied
  via `init.values` are strictly positive, as non-positive values may
  cause unrecoverable crashes during fitting
  ([\#1670](https://github.com/R-Lum/Luminescence/issues/1670)).

- It is now possible to disable the second-level bootstrap entirely by
  setting `bs.N = 0`. This setting corresponds to a classic bootstrap,
  as opposed to the recycled bootstrap that would otherwise be run by
  default ([\#1525](https://github.com/R-Lum/Luminescence/issues/1525);
  thanks to [@MarijnvanderMeij](https://github.com/MarijnvanderMeij) for
  reporting).

#### `calc_SourceDoseRate()`

- Source type `"Am-241"` was misspelled in the documentation and in the
  function as `"Am-214"` and has now been corrected. The latter form is
  no longer accepted
  ([\#1630](https://github.com/R-Lum/Luminescence/issues/1630)).

#### `calc_Statistics()`

- The function incorrectly ignored the error column whenever only some
  error values were exactly 0, which led to miscalculated weighted
  statistics. This was due to a regression introduced in v1.1.2;
  weighted mean, weighted median and the corresponding standard error
  and standard deviation are now set to `NA` in such cases, restoring
  the original behaviour
  ([\#1686](https://github.com/R-Lum/Luminescence/issues/1686)).

#### `fit_DoseResponseCurve()`

- If the (optional) `TnTx` column contains only `NA`s, the column is
  ignored instead of causing the entire dataset to be dropped
  ([\#1632](https://github.com/R-Lum/Luminescence/issues/1632)).

- The number of parameters for `fit.method = "DSE"` and `"QDR"` has been
  corrected to 5 and 3, respectively. For `"DSE"` this was a regression
  introduced in v1.3.0, when a new `Di` parameter was added to the
  `"DSE"` method without updating its parameter count; for `"QDR"`, the
  behaviour regressed in v1.0.0, when
  [`predict()`](https://rdrr.io/r/stats/predict.html) was introduced to
  replace the manual evaluation of the model fit. In both cases, this
  has no user-visible effect other than changing the number of dose
  points under which the function switches to using the “LIN” method
  ([\#1634](https://github.com/R-Lum/Luminescence/issues/1634),
  [\#1636](https://github.com/R-Lum/Luminescence/issues/1636)).

- When the root finding step failed during the Monte Carlo simulation
  for `fit.method = "OTORX"` and `mode = "extrapolation"`, the function
  incorrectly reverted to the `OTOR` model before attempting that
  iteration again. This turned out to be a simple typo, with minimal
  impact ([\#1727](https://github.com/R-Lum/Luminescence/issues/1727)).

- The Monte Carlo error estimation considered spurious contributions
  from iterations that failed to fit. This was caused by the result
  vector being initialised to 0 instead of `NA`, which resulted in a
  slight overestimation of errors when any MC model failed to fit
  ([\#1730](https://github.com/R-Lum/Luminescence/issues/1730)).

#### `fit_OSLLifeTimes()`

- The function no longer crashes when using a list containing an empty
  `RLum.Analysis` object
  ([\#1732](https://github.com/R-Lum/Luminescence/issues/1732)).

#### `merge_Risoe.BINfileData()`

- Argument `objects` has been renamed to `object`. The older name will
  still work, but it generates a deprecation warning
  ([\#1697](https://github.com/R-Lum/Luminescence/issues/1697)).

#### `merge_RLum()`

- Argument `objects` has been renamed to `object`. The older name will
  still work, but it generates a deprecation warning
  ([\#1697](https://github.com/R-Lum/Luminescence/issues/1697)).

#### `merge_RLum.Analysis()`

- Argument `objects` has been renamed to `object`
  ([\#1697](https://github.com/R-Lum/Luminescence/issues/1697)).

- The function no longer crashes when using a list containing an empty
  `RLum.Analysis` object
  ([\#1732](https://github.com/R-Lum/Luminescence/issues/1732)).

#### `merge_RLum.Results()`

- Argument `objects` has been renamed to `object`
  ([\#1697](https://github.com/R-Lum/Luminescence/issues/1697)).

#### `plot_AbanicoPlot()`

- The default background colour was incorrectly set to `NA`, which in
  some very specific cases would cause some overplotting, at least on
  MacOS ([\#1649](https://github.com/R-Lum/Luminescence/issues/1649)).

- The interactive plotting mode (`interactive = TRUE`) is more complete
  and renders a usable plot
  ([\#1664](https://github.com/R-Lum/Luminescence/issues/1664),
  [\#1696](https://github.com/R-Lum/Luminescence/issues/1696)).

- The function no longer crashes when using a list of data frames with
  different column names
  ([\#1705](https://github.com/R-Lum/Luminescence/issues/1705)).

- A misspecified `bw` argument now reverts to the default value of
  `"SJ"` recommended by base R, instead of the historical (and somewhat
  deprecated) setting of `"nrd0"`
  ([\#1708](https://github.com/R-Lum/Luminescence/issues/1708)).

- Datasets containing only one non-missing observation are no longer
  removed and are now plotted, but no density curve is drawn for them
  unless a numeric value is provided for the `bw` (bandwidth) argument
  ([\#1707](https://github.com/R-Lum/Luminescence/issues/1707); thanks
  to Annette Kadereit for reporting).

- Plot colours are now respected when one of the input data frames is
  automatically removed because it contains no non-missing observations
  ([\#1707](https://github.com/R-Lum/Luminescence/issues/1707); thanks
  to Annette Kadereit for reporting).

- The logic for the positioning of the boxplot has been slightly revised
  to avoid cases in which the boxplot was plotted over one of the axes
  or even completely outside of the visible area
  ([\#1713](https://github.com/R-Lum/Luminescence/issues/1713); thanks
  to Annette Kadereit for reporting).

#### `plot_DetPlot()`

- The `multicore` argument has been deprecated and is no longer
  functional. Its functionality has been replaced by the `cores`
  argument, which can be set to either a numeric value or to `NULL` to
  use all but two of the available cores
  ([\#1668](https://github.com/R-Lum/Luminescence/issues/1668)).

#### `plot_DoseResponseCurve()`

- The size of the repeated point has been slightly increased to make it
  more distinguishable
  ([\#1722](https://github.com/R-Lum/Luminescence/issues/1722)).

#### `plot_KDE()`

- The plot title is no longer drawn in a bold font, and the spacing
  between words in title and x-axis label has been refined so that the
  words no longer look attached
  ([\#1717](https://github.com/R-Lum/Luminescence/issues/1717)).

#### `plot_RadialPlot()`

- The function no longer crashes when the error column contains `NA`
  values. This was a regression introduced in v1.2.0
  ([\#1689](https://github.com/R-Lum/Luminescence/issues/1689)).

#### `plot_RLum()`

- The handling of `mtext` has been improved so that, when specified as a
  list, each element is dispatched (with recycling) to each object being
  plotted, making `mtext` behave like the `main` argument. This was a
  regression introduced in v1.2.0
  ([\#1676](https://github.com/R-Lum/Luminescence/issues/1676)).

#### `plot_RLum.Data.Curve()`

- If the `IRR_UNIT` field is present in a BIN file (version 03 or 04),
  this is used as unit measure in the axis labels instead of seconds
  ([\#1721](https://github.com/R-Lum/Luminescence/issues/1721)).

#### `plot_RLum.Data.Spectrum()`

- The setting `legend = FALSE` did not work as advertised and did not
  remove the legend, e.g., in `plot.type = "multiple.lines"`
  ([\#1702](https://github.com/R-Lum/Luminescence/issues/1702)).

- The argument `legend.text` was removed from the function definition
  but it’s still available through the `...` argument
  ([\#1702](https://github.com/R-Lum/Luminescence/issues/1702)).

#### `read_RF2R()`

- Headers generated by the upcoming `'RLumImage'` package are now
  supported
  ([\#1655](https://github.com/R-Lum/Luminescence/issues/1655); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

- Header parsing is now more robust and supports quoted strings
  containing spaces. Malformed header values no longer cause all headers
  to be lost: valid values are now stored in the `info` slot, while
  malformed entries are silently dropped and no longer produce a message
  ([\#1742](https://github.com/R-Lum/Luminescence/issues/1742); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

#### `read_XSYG2R()`

- The function no longer crashes when an empty `<sequence />` node is
  found. Such a node may be present if the reader encounters an empty
  position and would then automatically move on to the next.

#### `verify_SingleGrainData()`

- The message reported when `cleanup = TRUE` is used is now shorter and
  more readable as it compresses consecutive record indices into a range
  ([\#1647](https://github.com/R-Lum/Luminescence/issues/1647)).

#### `write_R2BIN()`

- Arguments `file` and `version` are now better validated
  ([\#1680](https://github.com/R-Lum/Luminescence/issues/1680)).

### Other changes

- We have expanded the family of snapshot tests by testing the function
  output in more cases, going from 12 to 85 output snapshots
  ([\#1638](https://github.com/R-Lum/Luminescence/issues/1638)).

- Functions
  [`plot_AbanicoPlot()`](https://r-lum.github.io/Luminescence/reference/plot_AbanicoPlot.md)
  and `plot_RLum.Data.Curve()` gained a hidden `.shiny` flag which can
  be set in combination with `interactive = TRUE` to return the `plotly`
  object instead of printing it. This was added to improve the
  interactive functionality within the `RLumShiny` package.

------------------------------------------------------------------------

## Changes in version 1.3.0 (2026-07-22)

CRAN release: 2026-07-22

See also the [write-up for Luminescence v1.3.0 on the REPLAY
website](https://replay.geog.uni-heidelberg.de/post/2026/07/luminescence-release-1.3.0/).

### Breaking changes

#### `fit_DoseResponseCurve()`

- In function `fit_DoseReponseCurve()` we modified how weights are
  handled. Up to v1.2.1, the default for `fit.weights` used a normalised
  inverse standard error approach, under the assumption that
  uncertainties scale with the dose. In hindsight, this appears to be
  short-sighted and not very well justified: individual relative
  uncertainties typically do not scale with the dose, but are
  independent except in exceptional cases. In consequence, we modified
  what values `fit.weights` accepts to accommodate the old and new
  approach. This has three immediate consequences:

  - The allowed input for `fit.weights` is no longer `logical`, but
    either `character` (`"inverse_var"`, `"inverse_std"`, or
    `"norm_inverse_std"`), `numeric`, or `NULL` (no weights);
  - The numerical output of `fit_DoseReponseCurve()` will differ, as the
    new default use inverse variance instead;
  - Users are now able to provide their own weights.

  These changes affect the numerical output of the following functions:
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md),
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md),
  [`analyse_SAR.TL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.TL.md),
  [`analyse_baSAR()`](https://r-lum.github.io/Luminescence/reference/analyse_baSAR.md),
  [`analyse_pIRIRSequence()`](https://r-lum.github.io/Luminescence/reference/analyse_pIRIRSequence.md),
  [`calc_Lamothe2003()`](https://r-lum.github.io/Luminescence/reference/calc_Lamothe2003.md),
  [`calc_Huntley2006()`](https://r-lum.github.io/Luminescence/reference/calc_Huntley2006.md),
  [`plot_DRCSummary()`](https://r-lum.github.io/Luminescence/reference/plot_DRCSummary.md),
  [`plot_DetPlot()`](https://r-lum.github.io/Luminescence/reference/plot_DetPlot.md).

  Although the changes in the numerical output may be inconvenient, we
  strongly advise updating regardless. The old results can still be
  reproduced using option `fit.weights = "norm_inverse_std"` in the
  affected functions.

- The `fit.method` parameters have undergone some renaming to make them
  more rigorous
  ([\#1604](https://github.com/R-Lum/Luminescence/issues/1604)):

  - `EXP` is now called `SSE` (single saturating exponential);
    similarly, `EXP+LIN` and `EXP OR LIN` are now `SSE+LIN` and
    `SSE OR LIN`, respectively
  - `EXP+EXP` is now called `DSE` (double saturating exponential)

  The previous method names are still functional, but will now raise a
  deprecation warning.

  These changes also affect the following functions:
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md),
  [`analyse_SAR.TL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.TL.md),
  [`analyse_baSAR()`](https://r-lum.github.io/Luminescence/reference/analyse_baSAR.md),
  [`analyse_pIRIRSequence()`](https://r-lum.github.io/Luminescence/reference/analyse_pIRIRSequence.md),
  [`analyse_Al2O3C_CrossTalk()`](https://r-lum.github.io/Luminescence/reference/analyse_Al2O3C_CrossTalk.md),
  [`analyse_Al2O3C_ITC()`](https://r-lum.github.io/Luminescence/reference/analyse_Al2O3C_ITC.md),
  [`calc_Huntley2006()`](https://r-lum.github.io/Luminescence/reference/calc_Huntley2006.md),
  [`plot_GrowthCurve()`](https://r-lum.github.io/Luminescence/reference/plot_GrowthCurve.md).

- Internally, the following model parameters have been renamed so they
  are consistent between models when they have a physical meaning
  ([\#1604](https://github.com/R-Lum/Luminescence/issues/1604)):

  - for `SSE`, `SSE+LIN` and `SSE OR LIN`: the `a`, `b` and `c`
    parameters are now called `N`, `D0` and `Di`, respectively
  - for `DSE`: the `a1`, `a2`, `b1`, `b2` parameters are now called
    `N1,`N2`,`D01`and`D02\`, respectively
  - for `GOK`: the `b` parameter is now called `D0`
  - for `OTOR`: the `Dint` parameter is now called `Di`
  - for `OTORX`: the `a` parameter is now called `Di`

- The output object data frame was expanded to contain columns for the
  `D63` and `D80` parameters used by `OTOR` and `OTORX`. Along with
  this, we modified the uncertainty calculation for `Dc`, `R`, `D63`,
  and `D80`: now we calculate the 25% and the 75% quantiles (in the
  “LOWER” and “UPPER” columns for each of those parameters) instead of
  returning the standard deviation, which did not make much sense. This
  means that the column `R.ERROR` is no longer available. Please note
  that the output table was also updated in
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md)
  and subsequent functions. As long as you access column values using
  their names rather than indices, these changes should not affect your
  existing scripts.

#### Other breaking changes

- In function
  [`calc_MinDose()`](https://r-lum.github.io/Luminescence/reference/calc_MinDose.md)
  we changed how the `sigmab` argument should be expressed in the
  `log = FALSE` case. Up to v1.2.1, it was required to be specified in
  the same absolute units used for the De values. From now on, it must
  be expressed in relative units as a ratio (e.g. 0.2 for 20 %). This
  makes the interpretation of the argument consistent between logged and
  unlogged models
  ([\#1548](https://github.com/R-Lum/Luminescence/issues/1548)).

- Plotting an object generated by
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md)
  via
  [`plot_RLum()`](https://r-lum.github.io/Luminescence/reference/plot_RLum.md)
  (or just [`plot()`](https://rdrr.io/r/graphics/plot.default.html))
  will no longer produce an abanico plot, but will redraw the plots
  originally created by
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md).
  This will work only for objects generated by the current package
  version, while the previous behaviour is maintained for objects
  generated by version up to 1.2.1. In any case, Abanico plots can still
  be created by calling
  [`plot_AbanicoPlot()`](https://r-lum.github.io/Luminescence/reference/plot_AbanicoPlot.md)
  directly
  ([\#1589](https://github.com/R-Lum/Luminescence/issues/1589)).

- The `summary` keywords accepted by the plotting functions have been
  uniformed throughout the package to match those used by
  [`calc_Statistics()`](https://r-lum.github.io/Luminescence/reference/calc_Statistics.md)
  ([\#1618](https://github.com/R-Lum/Luminescence/issues/1618)):

  - the names `sdrel`, `sdabs`, `serel` and `seabs` that were used by
    [`plot_Histogram()`](https://r-lum.github.io/Luminescence/reference/plot_Histogram.md)
    and
    [`plot_RadialPlot()`](https://r-lum.github.io/Luminescence/reference/plot_RadialPlot.md)
    are no longer recognised, and will be silently ignored; they have
    been replaced by `sd.rel`, `sd.abs`, `se.rel` and `se.abs`,
    respectively.
  - the names `weighted$mean` and `weighted$median` that were used by
    [`plot_DRTResults()`](https://r-lum.github.io/Luminescence/reference/plot_DRTResults.md)
    have been replaced by `mean.weighted` and `median.weighted`.

### New functions

- Function
  [`analyse_SAR.NCF()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.NCF.md)
  implements the natural sensitivity correction for the assessment of
  single aliquot regeneration based palaeodoses, proposed originally by
  Singhvi et al. (2011) and later implemented in Matlab by Kaushal et
  al. (2022). This is currently in beta, pending more testing on real
  data ([\#1091](https://github.com/R-Lum/Luminescence/issues/1091)).

### Bugfixes and changes

#### `analyse_baSAR()`

- The function no longer crashes if a list containing multiple empty
  objects is provided
  ([\#1598](https://github.com/R-Lum/Luminescence/issues/1598)).

#### `analyse_IRSAR.RF()`

- The `RF_nat.lim` and `RF_reg.lim` arguments are now checked to have
  the expected length (1 or 2 elements) to avoid crashes that occurred
  when they were misspecified
  ([\#1621](https://github.com/R-Lum/Luminescence/issues/1621)).

#### `analyse_SAR.CWOSL()`

- The default value for the `background_integral` argument has changed
  from `NA` to `NULL`. In v1.2.0 `NA` acquired the distinct meaning “do
  not subtract the background integral”, so using it as the implicit
  default changed user-facing behaviour. Switching the default to `NULL`
  restores the behaviour present up to v1.1.2, where integrals are
  applied only when both signal and background integrals are provided,
  and specifying only the signal integral results in no integrals being
  applied ([\#1526](https://github.com/R-Lum/Luminescence/issues/1526)).

- The `plot_singlePanels` argument produced no plots when set to 7 or 8
  ([\#1558](https://github.com/R-Lum/Luminescence/issues/1558)).

- The `dose.points` and `dose.points.test` arguments are now better
  validated, and a clearer error message will be reported if
  misspecified
  ([\#1583](https://github.com/R-Lum/Luminescence/issues/1583)).

#### `apply_EfficiencyCorrection()`

- The argument `spectral.efficiency` now directly supports a CSV-file
  input.

#### `calc_Huntley2006()`

- The function now requires at least 4 dose points (the natural dose,
  which is removed before fitting, plus at least 3 others). With fewer
  points, model fitting can fail or crash, as all models have 3
  parameters
  ([\#1572](https://github.com/R-Lum/Luminescence/issues/1572)).

#### `calc_MinDose()`

- If `init.values` is provided and `log = TRUE`, the `sigma` parameter
  is now initialised as `sigma / mu` instead of `log(sigma)`. The
  previous approach failed silently when `sigma < 1`, as the logarithm
  produced out-of-bounds parameter values, with the effect of leaving
  all parameters at their initial values
  ([\#1527](https://github.com/R-Lum/Luminescence/issues/1527); thanks
  to [@MarijnvanderMeij](https://github.com/MarijnvanderMeij) for
  reporting and suggesting a fix).

- The confidence intervals stored in the `RLum.Results` object are now
  always in the natural units, independently of the `log` argument
  ([\#1533](https://github.com/R-Lum/Luminescence/issues/1533); thanks
  to [@MarijnvanderMeij](https://github.com/MarijnvanderMeij) for
  reporting).

#### `calc_OSLLxTxRatio()`

- The `SN_RATIO_TnTx` value was wrongly returned as `Inf` if
  `use_previousBG` was set to `TRUE` and `background_integral = NA`. Now
  the function will return `NA` in this case, as stated in the function
  documentation
  ([\#1554](https://github.com/R-Lum/Luminescence/issues/1554)).

- The computation of `LxTx` has been fixed to compute the contribution
  of the `Tx` background correctly when `use_previousBG = TRUE`. This
  should result in very minor differences if the background counts for
  the `Lx` and `Tx` curves are similar
  ([\#1565](https://github.com/R-Lum/Luminescence/issues/1565)).

- The new `od_rates` argument activates an alternative approach for
  error estimation of Lx/Tx ratios based on Bluszcz, Adamiec and Herr
  (2015). This argument is also supported by
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md),
  [`analyse_pIRIRSequence()`](https://r-lum.github.io/Luminescence/reference/analyse_pIRIRSequence.md),
  and
  [`analyse_FadingMeasurement()`](https://r-lum.github.io/Luminescence/reference/analyse_FadingMeasurement.md)
  ([\#1390](https://github.com/R-Lum/Luminescence/issues/1390); thanks
  to [@andrzejbluszcz](https://github.com/andrzejbluszcz) for providing
  the mathematical description, contributing code and checking the
  implementation).

#### `calc_SourceDoseRate()`

- The `predict` argument has been extended to handle backwards and
  forward prediction.

- The function has been corrected so that, in case multiple measurement
  dates, the `predict` argument will be applied to the last date, as
  specified by the manual
  ([\#1609](https://github.com/R-Lum/Luminescence/issues/1609)).

- If multiple values are provided for `calib.date` when `predict` is
  used, only the last calibration date specified will be applied. This
  ensures that the source dose rates are computed consistently, rather
  than depending on R’s recycling rules for vectors
  ([\#1611](https://github.com/R-Lum/Luminescence/issues/1611)).

#### `calc_Statistics()`

- The values accepted by the `weight.calc` argument have been changed to
  align to the terminology used in
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md).
  Therefore, option `"square"` is now called `"inverse_var"`, and
  `"reciprocal"` is now called `"inverse_std"`. The previous names will
  continue to work, but will now raise a deprecation warning
  ([\#1615](https://github.com/R-Lum/Luminescence/issues/1615)).

#### `convert_Second2Gray()`

- Input validation was strengthened to avoid two possible crashes
  ([\#1537](https://github.com/R-Lum/Luminescence/issues/1537)).

#### `fit_DoseResponseCurve()`

- Argument `fit.weights` now supports a `numeric` vector as input. This
  gives more control over the fitting process and enables better
  comparison with other software, such as Python’s SciPy. In this case,
  the vector must be of the same length as the number of data points to
  fit, which is typical the number of `LxTx` points
  ([\#1536](https://github.com/R-Lum/Luminescence/issues/1536)).

- The `fit.weights` argument was reimplemented to different approaches
  for the weight computation. These can be specified by the keywords
  `"inverse_var"` (the new default, corresponding to `1/sigma^2`),
  `"inverse_std"` and `"norm_inverse_std"` (corresponding to the default
  up to v1.2.1). Moreover, `NULL` disables weights, while a `numeric`
  input enables the definition of own weights
  ([\#1539](https://github.com/R-Lum/Luminescence/issues/1539)).

- The `"QDR"` fit method is now less likely to fail due to an invalid
  choice of the starting point for the
  [`uniroot()`](https://rdrr.io/r/stats/uniroot.html) function
  ([\#1541](https://github.com/R-Lum/Luminescence/issues/1541)).

- The starting value of one of the parameters of the `SSE` model has
  been tweaked to remove a dependency of the results from the random
  values used during the Monte Carlo steps. This should make the results
  more stable, in particular for `mode = "extrapolation"`. This change
  may introduce some minor differences to the result of this function
  and of other functions that depend on it
  ([\#1552](https://github.com/R-Lum/Luminescence/issues/1552)).

- Vectors containing the starting values for some fitting parameters
  used during the Monte Carlo runs are no longer generated for
  `fit.method = "QDR"` and `"GOK"`, as they were unused in those models.
  This affects the state of the random number generator, so very minor
  numerical differences in the results are to be expected
  ([\#1568](https://github.com/R-Lum/Luminescence/issues/1568)).

- The models used to generate sensible starting points for `"SSE"`,
  `"DSE"`, `"SSE+LIN"`, `"GOK"`, `"OTOR"` and `"OTORX"` models now
  consider the `LxTx` errors as weights, which may improve the fitting
  in cases when the data to fit is highly irregular due to very large
  errors ([\#1570](https://github.com/R-Lum/Luminescence/issues/1570)).

- From the documentation, it was not always clear that the function
  expects columns with values in a particular order and does not look up
  column names (at least not all). Now the function is a little bit more
  flexible and automatically orders columns in the required order if
  column names that would somewhat match the expectations are used. As a
  positive side effect, the LxTx table produced by
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md)
  can be now inserted as input without further modification.
  ([\#1591](https://github.com/R-Lum/Luminescence/issues/1591); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

- Minor adjustment of the terminal feedback for better text alignment.
  Plus, remove reporting `Dc` for OTOR in favour of `D63` (`Dc` is still
  accessible in the output).

- Method “DSE” gains a `Di` parameter in the model for the offset
  ([\#1604](https://github.com/R-Lum/Luminescence/issues/1604)).

- Method “DSE” used to compute a starting point from 50 random points
  generated from the input data with the goal of finding a robust
  initialization point for the final fitting. However, this was not
  used, so those computations were effectively discarded. This has been
  fixed, and this should provide more robustness for this method
  ([\#1605](https://github.com/R-Lum/Luminescence/issues/1605)).

#### `fit_EmissionSpectra()`

- The function no longer crashes if a `frame` argument of length 0 is
  used ([\#1602](https://github.com/R-Lum/Luminescence/issues/1602)).

#### `get_RLum()`

- It is now possible to disable a potentially very long information
  message reported when the `subset` argument returns an empty list by
  setting `verbose = FALSE`. The `verbose` argument is also exposed in
  the [`subset()`](https://rdrr.io/r/base/subset.html) method for
  `RLum.Analysis` objects
  ([\#1587](https://github.com/R-Lum/Luminescence/issues/1587); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  highlighting the problem).

#### `merge_RLum.Results()`

- The function gained the `flatten` argument, which allows to control
  whether list elements should be flattened into a single list when
  merging ([\#1593](https://github.com/R-Lum/Luminescence/issues/1593)).

#### `plot_AbanicoPlot()`

- The summary text is no longer overprinted when multiple datasets are
  given as input and `summary.pos` is one of `"left"`, `"center"` or
  `"right"`
  ([\#1575](https://github.com/R-Lum/Luminescence/issues/1575)).

- The function no longer crashes when `z.0` is misspecified
  ([\#1579](https://github.com/R-Lum/Luminescence/issues/1579)).

#### `plot_DetPlot()`

- The function now allows passing the `dose_rate_source` argument to the
  analysis function via the `analyse_function.control` argument, as in
  `analyse_function.control = list(dose_rate_source = 4.07)`
  ([\#1561](https://github.com/R-Lum/Luminescence/issues/1561)).

#### `plot_DoseResponseCurve()`

- The error bars had been missing for `extrapolation` and `alternate`
  mode since v1.1.0. This error was introduced with commit cf299831 and
  remained unnoticed due to lack of graphical snapshots (a3ed7744).

- Add `...` support for arguments `lwd_drc`, `lty_drc`, and `col_drc` to
  enable further customisation of the dose-response curve.

- The function can now print the dose-response curves from an
  `RLum.Results` object created by
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md)
  ([\#1592](https://github.com/R-Lum/Luminescence/issues/1592); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

- The function crashed with a
  `object of type 'closure' is not subsettable` error if the fit could
  not be established and an object named `histogram` was present in the
  workspace or exposed in the namespace by another package.

#### `plot_DRTResults()`

- The plotting of a list of inputs with `summary.pos = "sub"` was
  regressed in v1.2.0, resulting in the summary statistics being printed
  one line down from their intended position
  ([\#1613](https://github.com/R-Lum/Luminescence/issues/1613)).

#### `plot_KDE()`

- The default background colour was incorrectly set to `NA`, which in
  some cases, such as when plotting to a png file or in RStudio (at
  least on MacOS), corresponds to a transparent background. This could
  cause the KDE plot to appear to be drawn over an existing plot
  ([\#1556](https://github.com/R-Lum/Luminescence/issues/1556)).

- The summary text is no longer overprinted when multiple datasets are
  given as input and `summary.pos` is one of `"left"`, `"center"` or
  `"right"`
  ([\#1575](https://github.com/R-Lum/Luminescence/issues/1575)).

#### `plot_RadialPlot()`

- The summary text is no longer overprinted when multiple datasets are
  given as input and `summary.pos` is one of `"left"`, `"center"` or
  `"right"`
  ([\#1575](https://github.com/R-Lum/Luminescence/issues/1575)).

- The function no longer crashes if `centrality` is set to a numerical
  value of length shorter than the number of input datasets
  ([\#1577](https://github.com/R-Lum/Luminescence/issues/1577)).

#### `plot_RLum.Results()`

- The function can now plot objects generated by
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md)
  instead of returning silently. This also allows using
  [`plot_RLum()`](https://r-lum.github.io/Luminescence/reference/plot_RLum.md)
  on those objects to obtain the same output of
  [`plot_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/plot_DoseResponseCurve.md)
  ([\#1550](https://github.com/R-Lum/Luminescence/issues/1550)).

- Plotting an object produced by
  [`calc_AliquotSize()`](https://r-lum.github.io/Luminescence/reference/calc_AliquotSize.md)
  now supports that function’s full range of plot customisation
  arguments via `...`
  ([\#1585](https://github.com/R-Lum/Luminescence/issues/1585)).

- Plotting an object generated by
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md)
  will no longer call
  [`plot_AbanicoPlot()`](https://r-lum.github.io/Luminescence/reference/plot_AbanicoPlot.md)
  but will redraw the plots originally created by
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md)
  ([\#1589](https://github.com/R-Lum/Luminescence/issues/1589)).

#### `plot_RLum.Data.Spectrum()`

- If the function was called with `plot.type = "interactive"`, the error
  `plot.new has not been called yet` appeared in the terminal. This was
  a regression introduced in v1.1.2, and has now been fixed.

- If the column names are replaced by the index, the default y-axis
  label is now preset to “Channel index”, but it can be overwritten
  using the `ylab` function argument. This should avoid cases where the
  user overlooks the warning and struggles to understand the axis
  values.

- The `plot.type = "transect"` now scales the y-axis automatically (can
  be overwritten with `zlim`).

- The `plot.type = "transect"` gained support for a few new arguments:
  `add` (to add additional transects to an existing plot), `smooth`
  (basic curve smoothing), `transect_mode` to control the integration
  method (`sum` the default, `mean`, `median`, `min`, `max`)

- For `plot.type = "multiple.lines"` the number of legend entries is
  limited to 30 to avoid excessive overplotting; it can be overwritten
  by setting `legend.text`.

#### `plot_ViolinPlot()`

- Numeric coordinates for `summary.pos` are now respected
  ([\#1596](https://github.com/R-Lum/Luminescence/issues/1596)).

#### `read_Daybreak2R()`

- Information about irradiation doses are now more easily retrievable
  from the `info` element
  ([\#1563](https://github.com/R-Lum/Luminescence/issues/1563); thanks
  to [@andrzejbluszcz](https://github.com/andrzejbluszcz) for the code
  contribution).

#### `remove_RLum()`

- The function no longer accepts unnamed arguments
  ([\#1529](https://github.com/R-Lum/Luminescence/issues/1529)).

------------------------------------------------------------------------

## Changes in version 1.2.1 (2026-03-25)

CRAN release: 2026-03-25

See also the [write-up for Luminescence v1.2.1 on the REPLAY
website](https://replay.geog.uni-heidelberg.de/post/2026/03/luminescence-release-1.2.1/).

### Bugfixes and changes

#### `analyse_IRSAR.RF()`

- A work array in the C++ implementation of the sliding method was not
  correctly initialised when `n.MC = 1`. This was spotted by the
  `valgrind` memory debugger run by CRAN, and triggered a request to
  resubmit the package
  ([\#1479](https://github.com/R-Lum/Luminescence/issues/1479)).

#### `analyse_SAR.TL()`

- The `integral_input` argument was not sufficiently validated when
  checking for deprecated arguments
  ([\#1483](https://github.com/R-Lum/Luminescence/issues/1483)).

#### `calc_OSLLxTxRatio()`

- The computation of `sigmab` was overaccounting the contribution of the
  background integral as it generated sub-intervals that overlapped by
  one element (the last value in an interval with the first of the
  next). It was also mistakenly computing `abs(var(Y.i) - mean(Y.i))`
  when instead it should have truncated negative values to zero, as in
  `max(var(Y.i) - mean(Y.i), 0)`: this means that if the data follows a
  Poisson distribution, `sigmab` will be computed to be 0, instead of a
  possibly large positive value. These changes affect results generated
  by
  [`analyse_baSAR()`](https://r-lum.github.io/Luminescence/reference/analyse_baSAR.md),
  [`analyse_FadingMeasurement()`](https://r-lum.github.io/Luminescence/reference/analyse_FadingMeasurement.md),
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md),
  [`analyse_pIRIRSequence()`](https://r-lum.github.io/Luminescence/reference/analyse_pIRIRSequence.md)
  and
  [`plot_DetPlot()`](https://r-lum.github.io/Luminescence/reference/plot_DetPlot.md)
  as they call this function
  ([\#1491](https://github.com/R-Lum/Luminescence/issues/1491),
  [\#1495](https://github.com/R-Lum/Luminescence/issues/1495); thanks to
  [@AndrzejBluszcz](https://github.com/AndrzejBluszcz) for reporting and
  fixing).

- Errors are now computed also when `background_integral = NA`. When
  this feature was first introduced in v1.2.0, errors were set to `NA`,
  which in turn led to miscomputing the `De.error` as 0. Now, instead,
  the error calculation simplifies to the error component coming from
  the signal integral, so that downstream uses (for example, in
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md))
  can produce a correct `De.error`. Note that when
  `background_integral = NA`, `sigmab` is returned as `NA`, as
  Galbraith’s method of computing it cannot be applied
  ([\#1504](https://github.com/R-Lum/Luminescence/issues/1504); thanks
  to Annette Kadereit for reporting).

#### `calc_TLLxTxRatio()`

- The function now checks that the input data frames contain 2 columns
  instead of crashing if they are malformed
  ([\#1501](https://github.com/R-Lum/Luminescence/issues/1501)).

#### `calc_WodaFuchs()`

- The curvature was computed but never used. As its implementation
  looked fragile, the line of code that computed it was commented out
  ([\#223](https://github.com/R-Lum/Luminescence/issues/223)).

#### `convert_CW2HMi()`, `convert_CW2LMi()`, `convert_CW2PMi()`

- The functions stop early if the input object contains duplicate times.
  Previously this generated a warning but produced results according to
  whatever [`approx()`](https://rdrr.io/r/stats/approxfun.html) decided
  to keep. We believe that instead the user should be in charge of
  removing duplicated values, so that they can better assess which
  should be kept or why there are duplicates at all
  ([\#1485](https://github.com/R-Lum/Luminescence/issues/1485)).

#### `fit_OSLLifeTimes()`

- The function will remove any `NA` or `NaN` values from `signal_range`
  before using it
  ([\#1497](https://github.com/R-Lum/Luminescence/issues/1497)).

- The function wrongly rejected inputs such as `signal_range = 1:2` due
  to incorrect argument validation. Note, however, that now the function
  will check the number of values set in `signal_range`, and produce an
  error (instead of a warning) if more than 2 values are specified
  ([\#1506](https://github.com/R-Lum/Luminescence/issues/1506)).

- The function no longer crashes if arguments of length 0 (such as
  `NULL`) are passed via `...`
  ([\#1514](https://github.com/R-Lum/Luminescence/issues/1514)).

#### `fit_ThermalQuenching()`

- The function now checks that the input dataset contains at least 4
  points, and stops with an error if that is not the case. This avoids
  possibly wrong fit results and the corresponding warnings from
  `nlsLM()`
  ([\#1512](https://github.com/R-Lum/Luminescence/issues/1512)).

#### `normalise_RLum()`

- The function crashed if `norm = NA` was used
  ([\#1489](https://github.com/R-Lum/Luminescence/issues/1489); thanks
  to [@JohannesFriedrich](https://github.com/JohannesFriedrich) for
  reporting).

#### `plot_DRT()`

- A regression introduced in v1.2.0 caused the summary text to appear in
  black instead of colour for the very specific case of a dataset that
  contained a number of points equal to the total number of datasets in
  the input list
  ([\#1516](https://github.com/R-Lum/Luminescence/issues/1516)).

- When a list of datasets was provided, x-axis ticks were drawn only up
  to the size of the first dataset
  ([\#1518](https://github.com/R-Lum/Luminescence/issues/1518)).

- A regression introduced in v1.1.2 caused the `na.rm` argument to
  behave in the opposite way as expected. This has been corrected so
  that the default setting of `na.rm = FALSE` will not remove the `NA`
  values. Moreover, the function no longer crashes if all errors are
  `NA` and `na.rm = FALSE`
  ([\#1520](https://github.com/R-Lum/Luminescence/issues/1520)).

- The function no longer crashes if the input data frames don’t have
  names or if they contain a different number of columns
  ([\#1522](https://github.com/R-Lum/Luminescence/issues/1522)).

#### `plot_KDE()`

- A regression introduced in v1.2.0 caused the rug to have uneven tick
  lengths if a list of datasets of different size was provided, which
  could lead to very long rug lines for the smaller dataset
  ([\#1508](https://github.com/R-Lum/Luminescence/issues/1508)).

#### `use_DRAC()`

- The function has been updated to accept the DRAC v1.3 input template.
  This doesn’t appear to be different from the v1.2 template apart from
  the updated version number in the header row
  ([\#1311](https://github.com/R-Lum/Luminescence/issues/1311)).

#### `verify_SingleGrainData()`

- The function better validates all its arguments
  ([\#1487](https://github.com/R-Lum/Luminescence/issues/1487)).

------------------------------------------------------------------------

## Changes in version 1.2.0 (2026-03-12)

CRAN release: 2026-03-12

See also the [write-up for Luminescence v1.2.0 on the REPLAY
website](https://replay.geog.uni-heidelberg.de/post/2026/03/luminescence-release-1.2.0/).

### Breaking changes

- All import functions will now always append the detector used to the
  `recordType` slot of the `RLum.Data.Curve` object generated, for
  consistency with what has always been done by
  [`read_XSYG2R()`](https://r-lum.github.io/Luminescence/reference/read_XSYG2R.md).
  The following functions have been modified to support this new
  behaviour:

  - [`read_Daybreak2R()`](https://r-lum.github.io/Luminescence/reference/read_Daybreak2R.md)
  - [`read_PSL2R()`](https://r-lum.github.io/Luminescence/reference/read_PSL2R.md)
  - [`read_RF2R()`](https://r-lum.github.io/Luminescence/reference/read_RF2R.md)
  - `read_SPE2()`
  - `Risoe.BINfileData2RLum.Data.Curve()` In most cases, this is the
    string “(PMT)” for BIN/BINX, PSL and Daybreak files; in the
    remaining cases the string “(NA)” is appended. The following example
    files have been updated to reflect these changes:
  - `ExampleData.RLum.Analysis`
  - `ExampleData.portableOSL` As a consequence of these changes, default
    titles for curve plots will now also contain the detector string.
    This may potentially disrupt code that uses strict equality (`==`)
    when selecting curves based on their `recordType`
    ([\#1275](https://github.com/R-Lum/Luminescence/issues/1275),
    [\#1286](https://github.com/R-Lum/Luminescence/issues/1286)).

- Function
  [`read_XSYG2R()`](https://r-lum.github.io/Luminescence/reference/read_XSYG2R.md)
  will now prepend an underscore to the `recordType` slot of the
  `RLum.Data.Curve` object generated from an XSYG file for all objects
  after the first curve in a record. This will allow an easier way to
  differentiate the curves to analyse (for example, “OSL (UVVIS”) from
  those that are not useful in the analysis (for example, “\_OSL (NA)“)
  ([\#1276](https://github.com/R-Lum/Luminescence/issues/1276)).

- The `@info` slot returned by function
  [`read_XSYG2R()`](https://r-lum.github.io/Luminescence/reference/read_XSYG2R.md)
  no longer contains a `name` field: this has been replaced by
  `sequenceName`, to differentiate it from the newly-added `recordName`
  ([\#1239](https://github.com/R-Lum/Luminescence/issues/1239),
  [\#1387](https://github.com/R-Lum/Luminescence/issues/1387)).

- Functions
  [`calc_OSLLxTxRatio()`](https://r-lum.github.io/Luminescence/reference/calc_OSLLxTxRatio.md),
  [`calc_OSLLxTxDecomposed()`](https://r-lum.github.io/Luminescence/reference/calc_OSLLxTxDecomposed.md),
  [`calc_TLLxTxRatio()`](https://r-lum.github.io/Luminescence/reference/calc_TLLxTxRatio.md)
  and
  [`analyse_SAR.TL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.TL.md)
  return two extra columns, `SN_RATIO_LnLx` and `SN_RATIO_TnTx`, in
  their result object. This may disrupt code that relies on column
  indices instead of column names
  ([\#1281](https://github.com/R-Lum/Luminescence/issues/1281),
  [\#1330](https://github.com/R-Lum/Luminescence/issues/1330),
  [\#1436](https://github.com/R-Lum/Luminescence/issues/1436)).

See [this post on the REPLAY
website](https://replay.geog.uni-heidelberg.de/post/2026/01/upcoming-breaking-changes-in-luminescence/)
for more information and advice on how to deal with these changes.

### New functions

- [`normalise_RLum()`](https://r-lum.github.io/Luminescence/reference/normalise_RLum.md):
  This function enables a fast normalisation of `RLum.Data.Curve-class`,
  `RLum.Data.Spectrum-class`, `RLum.Data.Image-class` and their
  combination in `RLum.Analysis-class` objects. Normalisation was
  already possible for plotting (e.g.,
  `plot_RLum.Data.Curve(…, norm = TRUE)`), which uses an internal
  function called `.normalise_curves()` to do the job. With
  [`normalise_RLum()`](https://r-lum.github.io/Luminescence/reference/normalise_RLum.md)
  we expose this functionality to `RLum-class` objects and enable a
  convenient normalisation of values that might come in handy in same
  cases. Normalised values are only count values. Currently implemented
  is normalisation via keywords, such as `"max"`, `"min"`, `"first"`,
  `"last"`, `"huot"`, `"intensity"`. Additionally, the function supports
  normalisation to a positive number
  ([\#1250](https://github.com/R-Lum/Luminescence/issues/1250) by
  [@RLumSK](https://github.com/RLumSK),
  [\#1300](https://github.com/R-Lum/Luminescence/issues/1300)).

- [`read_BINXLOG2R()`](https://r-lum.github.io/Luminescence/reference/read_BINXLOG2R.md):
  This function enables the salvaging of log files created by a Risø
  reader into R as `RLum.Analysis-class`. It also allows for exporting
  these files into a BIN/BINX format. While the function has been tested
  on a few examples, it is important to note that log files are not a
  well-defined data format. This function is intended for use in cases
  where you have a corrupted BIN/BINX file but a complete log file is
  still available. Supported log formats are TL, OSL, and IRSL curves.
  All other formats are ignored
  ([\#1241](https://github.com/R-Lum/Luminescence/issues/1241) by
  [@RLumSK](https://github.com/RLumSK); thanks to Michael Kenzler for
  bringing this to our attention).

### Removed functions and deprecations

- Functions `github_branches()`, `github_commits()`, `github_issues()`,
  `is.RLum()`, `is.RLum.Analysis()`, `is.RLum.Data()`,
  `is.RLum.Data.Curve()`, `is.RLum.Data.Image()`,
  `is.RLum.Data.Spectrum()` and `is.RLum.Results()` (deprecated since
  1.1.2) have been removed
  ([\#1242](https://github.com/R-Lum/Luminescence/issues/1242)).

- Function `install_DevelopmentVersion()` has been removed as it relied
  on the now deprecated
  [`devtools::install_github()`](https://devtools.r-lib.org/reference/install-deprecated.html).
  Equivalent functionality is available via
  `pak::pkg_install("R-Lum/Luminescence")`
  ([\#1453](https://github.com/R-Lum/Luminescence/issues/1453)).

### Bugfixes and changes

#### `analyse_Al2O3C_CrossTalk()`

- The `signal_integral` argument was silently ignored
  ([\#1428](https://github.com/R-Lum/Luminescence/issues/1428)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `analyse_Al2O3C_ITC()`

- The function used to output a suppressed error message instead of
  validating the input ahead of that
  ([\#1256](https://github.com/R-Lum/Luminescence/issues/1256)).

- The `signal_integral` argument was silently ignored
  ([\#1428](https://github.com/R-Lum/Luminescence/issues/1428)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `analyse_Al2O3C_Measurement()`

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `analyse_baSAR()`

- The function has been updated to use
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md)
  and
  [`plot_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/plot_DoseResponseCurve.md)
  instead of
  [`plot_GrowthCurve()`](https://r-lum.github.io/Luminescence/reference/plot_GrowthCurve.md).
  This should not have any visible difference other than the renaming of
  two arguments: `output.plot` has been renamed to `plot_drc`, while
  `output.plotExtended` has been renamed to `plot_extended`. The older
  names will still work but generate a deprecation warning
  ([\#1244](https://github.com/R-Lum/Luminescence/issues/1244)).

- Arguments `signal.integral`, `background.integral`,
  `signal.integral.Tx` and `background.integral.Tx` have been renamed to
  `signal_integral`, `background_integral`, `signal_integral_Tx` and
  `background_integral_Tx`, respectively. The older names will still
  work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The function no longer crashes if `aliquot_range` specifies
  non-positive indices or if `source_doserate = 0`
  ([\#1424](https://github.com/R-Lum/Luminescence/issues/1424),
  [\#1426](https://github.com/R-Lum/Luminescence/issues/1426)).

#### `analyse_FadingMeasurement()`

- The plots were affected by a bug in
  [`plot_RLum.Analysis()`](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Analysis-method.md),
  so that the output was unnecessarily split over two pages
  ([\#1247](https://github.com/R-Lum/Luminescence/issues/1247)).

- Arguments `signal.integral` and `background.integral` have been
  renamed to `signal_integral`, `background_integral`, respectively. The
  older names will still work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `analyse_IRSAR.RF()`

- The `slide$squared_residuals` field of the `@data` slot in the
  `RLum.Results` object returned by the function is no longer a 1-column
  matrix, but a plain numeric vector
  ([\#1254](https://github.com/R-Lum/Luminescence/issues/1254)).

#### `analyse_pIRIRSequence()`

- Arguments `signal.integral.min`, `signal.integral.max`,
  `background.integral.min` and `background.integral.max` have been
  replaced by `signal_integral` and `background_integral`: each of them
  now defines a vector of channels for the respective integrals. The
  older names will still work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The function crashed if called on an empty list
  ([\#1372](https://github.com/R-Lum/Luminescence/issues/1372)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `analyse_portableOSL()`

- Argument `signal.integral` has been renamed to `signal_integral`. The
  older name will still work but generates a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `analyse_SAR.CWOSL()`

- If `mode = "alternate"`, the dose value is no longer reset
  automatically. If the first dose point was \> 0, the function detected
  a dose-recovery test and automatically reset this dose point to 0.
  While this is likely convenient in 9 out of 10 cases, it caused
  trouble if the `mode = "alternate"` (passed on to
  [`fit_DoseResponseCurve()`](https://r-lum.github.io/Luminescence/reference/fit_DoseResponseCurve.md))
  because it modified the first dose point and this required additional
  handling afterwards. Please keep in mind that you have to redefine the
  recuperation reference in such a case: this is wanted and not a bug
  (fixed in commit 9ff29bf).

- The order of columns in the `rejection.criteria` data frame that is
  output by the function has been changed so that the `UID` column
  appears now first. This is meant to facilitate seeing visually to what
  aliquot each criteria belongs to. While the `UID` values are
  random-looking alphanumeric values, they can identify univocally an
  aliquot also after merge operations
  ([\#1172](https://github.com/R-Lum/Luminescence/issues/1172)).

- A new argument, `dose_rate_source`, was added to allow users to
  specify a value for the source dose rate and display values in Gy,
  rather than seconds. Previously, this was only possible by using a
  factor with the `dose.points` argument. However, setting it manually
  was particularly inconvenient if the dose points were already
  extracted automatically, as it required users to insert dose values
  manually regardless of the automated extraction. This argument is also
  available in other functions that wrap around
  [`analyse_SAR.CWOSL()`](https://r-lum.github.io/Luminescence/reference/analyse_SAR.CWOSL.md)
  (fixed in commit 4fc985d).

- The function warns if the most common curve type (which is the one
  used in the analysis) matches multiple record types, as this may be a
  sign that the user has forgotten to select the correct set of curves
  to analyze
  ([\#1269](https://github.com/R-Lum/Luminescence/issues/1269)).

- A new signal-to-noise ratio rejection criterion has been added, with
  default threshold of 50 (controllable by setting the `sn.ratio`
  parameter in the `rejection.criteria` list to a different value). By
  default it uses the signal-to-noise value computed for the natural
  curve, but a different curve can be specified via the `sn_reference`
  parameter in the `rejection.criteria` list
  ([\#1284](https://github.com/R-Lum/Luminescence/issues/1284)).

- Arguments `signal.integral.min`, `signal.integral.max`,
  `background.integral.min` and `background.integral.max` have been
  replaced by `signal_integral`, `background_integral`,
  `signal_integral_Tx` and `background_integral_Tx`: each of them now
  defines a vector of channels for the respective integrals. The older
  names will still work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- When rejection criteria are set to `NA`, in the plot we now only show
  the value calculated (say, 1.1) instead of incorrectly showing `NA`s
  for both the sign and the threshold (as in `1.1 NA NA`) which would
  look ugly and confusing
  ([\#1318](https://github.com/R-Lum/Luminescence/issues/1318)).

- The rejection criteria for the highest dose points was not considered
  correctly, and in most cases validated to `"FAILED"` even for
  thresholds set to `NA` or `Inf` (fixed in commit 3562bca).

- It is now possible to consider value uncertainties in the computation
  of some rejection criteria (currently only `recycling.ratio`,
  `recuperation.rate` and `exceed.max.point`) by setting
  `consider.uncertainties = TRUE` in the `rejection.criteria` list. This
  is disabled by default to preserve existing behaviour
  ([\#1325](https://github.com/R-Lum/Luminescence/issues/1325)).

- The function now supports setting `background_integral = NA`, in which
  case no background integral is subtracted
  ([\#1385](https://github.com/R-Lum/Luminescence/issues/1385); thanks
  to Annette Kadereit for reporting).

- If the function processes a list of objects, as is the typical
  scenario, the aliquot number (not the position number) is returned.
  The aliquot number represents the consecutive number of objects
  processed.

- Add support to control the legend size and the legend symbols via
  `legend.cex` and `legend.pch` (fixed in commit 9ec687d).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

- When `OSL.component` is specified, the function now checks that the
  input object was actually processed by
  `OSLdecomposed::RLum.OSL_decomposition()`, in order to return a
  warning message when that is not the case
  ([\#1464](https://github.com/R-Lum/Luminescence/issues/1464)).

- Curves with `recordType` starting with `_` are automatically removed.
  This allows to analyse an XSYG file directly without (in many cases)
  any manual intervention required. This behaviour can be changed by
  setting argument `method_control = list(auto_curve_removal = FALSE)`
  ([\#1468](https://github.com/R-Lum/Luminescence/issues/1468)).

#### `analyse_SAR.TL()`

- Argument `signal.integral` has been renamed to `signal_integral`. The
  older name will still work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The `integral_input` argument now accepts options “channel” (as
  before) and “measurement” (instead of “temperature”). This was done to
  uniform the choices accepted by the argument throughout the package.
  The older name will still work but generates a deprecation warning
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `apply_EfficiencyCorrection()`

- The function no longer produces an invalid object when the
  interpolation range is outside of the wavelength range of the
  `RLum.Data.Spectrum` object
  ([\#1402](https://github.com/R-Lum/Luminescence/issues/1402)).

#### `calc_AverageDose()`

- The `RLum.Results` returned now contains a `$data` field to store the
  input data for consistency with similar functions, and two columns
  have been appended to the end of the `$summary` field for internal use
  ([\#1455](https://github.com/R-Lum/Luminescence/issues/1455)).

#### `calc_CobbleDoseRate()`

- Argument `input` has been renamed to `object`. The older name will
  still work but generates a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

#### `calc_CommonDose()`

- The function incorrectly disallowed setting `sigmab > 1` when
  `log = FALSE` due to excessively strict input validation
  ([\#1343](https://github.com/R-Lum/Luminescence/issues/1343)).

#### `calc_FiniteMixture()`

- The function didn’t allow inputs such as `n.components = 1:3`,
  enforcing the usage of `n.components = 2:3` instead. This check, added
  in v1.1.0, was unnecessarily stringent and has been reverted
  ([\#1458](https://github.com/R-Lum/Luminescence/issues/1458)).

#### `calc_gSGC()`

- The function no longer crashes if `n.MC` is set to 0
  ([\#1327](https://github.com/R-Lum/Luminescence/issues/1327)).

#### `calc_MaxDose()`

- The De estimates produced when `bootstrap = TRUE` were not transformed
  back to the original scale before being returned to the user
  ([\#1351](https://github.com/R-Lum/Luminescence/issues/1351)).

#### `calc_MinDose()`

- The function now set non-positive De values to `NA` when `log = TRUE`,
  which used to lead to a crash when combined with `bootstrap = TRUE`
  ([\#1313](https://github.com/R-Lum/Luminescence/issues/1313)).

- The bootstrap results stored in the `@data$bootstrap$pairs$gamma`
  matrix are now correctly converted to the normal scale for log models.
  This fixes a regression introduced in v1.0.0, which caused those
  values to be stored in the log scale
  ([\#1345](https://github.com/R-Lum/Luminescence/issues/1345)).

- The function now stores the bootstrap results in the `summary` slot
  when `bootstrap = TRUE`. Moreover, summary results are printed to the
  terminal also when using bootstrap
  ([\#1336](https://github.com/R-Lum/Luminescence/issues/1336); thanks
  to [@feldsparlover](https://github.com/feldsparlover) and Arindam
  Biswas for reporting and to Marijn van der Meij for checking the
  implementation).

- The function crashed when bootstrapping with `bs.N = 1`. Now the
  `bs.N` parameter is silently reset to 2 in that case, although such
  low values are discouraged as they may trigger a warning during loess
  fitting ([\#1355](https://github.com/R-Lum/Luminescence/issues/1355)).

- The computation of frequencies of bootstrap replicates has been fixed
  to be sample-wise, while before it was mistakenly computed as a
  cumulative sum over all samples. In our tests, the difference in
  results produced by the two implementations appears to be minimal
  ([\#1374](https://github.com/R-Lum/Luminescence/issues/1374)).

#### `calc_OSLLxTxDecomposed()`

- The data frame returned by the function now contains two additional
  columns, `SN_RATIO_LnLx` and `SN_RATIO_TnTx` (containing `NA`) for
  consistency with the output produced by
  [`calc_OSLLxTxRatio()`](https://r-lum.github.io/Luminescence/reference/calc_OSLLxTxRatio.md)
  ([\#1330](https://github.com/R-Lum/Luminescence/issues/1330)).

#### `calc_OSLLxTxRatio()`

- The data frame returned by the function now contains two additional
  columns, `SN_RATIO_LnLx` and `SN_RATIO_TnTx`. This is the
  signal-to-noise ratio for the respective shine-down curves for `Lx`
  and `Tx`
  ([\#1281](https://github.com/R-Lum/Luminescence/issues/1281)).

- Arguments `signal.integral`, `background.integral`,
  `signal.integral.Tx` and `background.integral.Tx` have been renamed to
  `signal_integral`, `background_integral`, `signal_integral_Tx` and
  `background_integral_Tx`, respectively. The older names will still
  work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The function can now accept lists for its `Lx.data` and `Tx.data`
  arguments, in which case it will self-call. This can simplify using
  the function, as it’s no longer necessary to write a loop to process
  all records
  ([\#1299](https://github.com/R-Lum/Luminescence/issues/1299)).

- The function now supports setting `signal_integral` to a chosen set of
  channels while setting `background_integral = NA`. In this case, no
  background integral is subtracted and the error calculation and the
  signal-to-noise ratio will report `NA` values
  ([\#1375](https://github.com/R-Lum/Luminescence/issues/1375)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of time or
  temperature, in which case the function performs an automatic
  conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `calc_TLLxTxRatio()`

- Argument `signal.integral` has been renamed to `signal_integral`. The
  older name will still work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of
  temperature, in which case the function performs an automatic
  conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `combine_De_Dr()`

- The function crashed if the `Age_range` argument contained missing
  values ([\#1378](https://github.com/R-Lum/Luminescence/issues/1378)).

#### `convert_CW2pHMi()` and `convert_CW2pPMi()`

- The function now checks if the results of the approximation step are
  not valid because all points lie outside of the computed interpolation
  range, which can happen if the input data is misspecified
  ([\#1295](https://github.com/R-Lum/Luminescence/issues/1295)).

#### `correct_PMTLinearity()`

- The function, introduced in v1.1.2, unintentionally came with a major
  flaw, in that it did nothing on a single `RLum.Data.Curve()` object
  (fixed in commit 1d978cf).

- If the channel resolution was not changing, the function produced
  `NaN` values even in cases where dead time was not corrected (fixed in
  commit 1d978cf).

#### `convert_Concentration2DoseRate()`

- Argument `input` has been renamed to `object`. The older name will
  still work but generates a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

- The interpolation of attenuation values has been corrected so that it
  will not unexpectedly fail if a non-integer value for the grain size
  is provided, as long as it’s in the valid range
  ([\#1444](https://github.com/R-Lum/Luminescence/issues/1444); thanks
  to Christina Neudorf for reporting).

#### `convert_CW2p*()`

- Argument `values` has been renamed to `object`. The older name will
  still work but generates a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

#### `convert_Second2Gray()`

- The `dose_rate` argument is now better validated
  ([\#1439](https://github.com/R-Lum/Luminescence/issues/1439)).

#### `convert_SG2MG()`

- The function crashed if used on an object resulting from a subset
  operation, as it used the rownames (which may no longer correspond to
  row indices) to index into the `METADATA` slot
  ([\#1415](https://github.com/R-Lum/Luminescence/issues/1415)).

- The function now exits cleanly instead of crashing if more than one
  input filenames are provided
  ([\#1446](https://github.com/R-Lum/Luminescence/issues/1446)).

#### `extract_IrradiationTimes()`

- The function no longer crashes if the input object contains no
  `position` field in its info object
  ([\#1466](https://github.com/R-Lum/Luminescence/issues/1466)).

#### `fit_CWCurve()`

- Argument `values` has been renamed to `object`. The older name will
  still work but generates a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

#### `fit_DoseResponseCurve()`

- The C++ implementation of the GOK function has been tweaked to avoid
  some repeated computations in a loop. Given the different ordering of
  computations (although mathematically equivalent), there will be small
  differences in the numerical output when `fit.method = "GOK"` is used
  ([\#1277](https://github.com/R-Lum/Luminescence/issues/1277)).

- The fit message reported is now also stored in the `@info` slot of the
  object returned by the function
  ([\#1362](https://github.com/R-Lum/Luminescence/issues/1362)).

- The function now consistently returns the material specific parameter
  `R` for `OTOR` and `OTORX` and its uncertainty (fixed in commit
  9b4d6bd).

#### `fit_LMCurve()`

- Arguments `values` and `values.bg` have been renamed to `object` and
  `object.bg`, respectively. The older names will still work but
  generate a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

- The function now checks that the number of data points provided is
  large enough to fit the requested number of components
  ([\#1448](https://github.com/R-Lum/Luminescence/issues/1448)).

#### `get_RLum()`

- An internal optimization increased the performance of the function by
  over 50% in some particular cases, such as when merging a large number
  of `RLum.Analysis` object
  ([\#1271](https://github.com/R-Lum/Luminescence/issues/1271)).

#### `merge_RLum.Risoe.BINfileData()`

- Argument `input.objects` has been renamed to `objects`. The older name
  will still work but generates a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

#### `merge_RLum.Data.Spectrum()`

- The function no longer warns unnecessarily if the RLum.Data.Spectrum
  object contains no column names
  ([\#1450](https://github.com/R-Lum/Luminescence/issues/1450)).

#### `plot_AbanicoPlot()`

- When the input data is an `RLum.Results` object generated by
  [`calc_AverageDose()`](https://r-lum.github.io/Luminescence/reference/calc_AverageDose.md),
  [`calc_CentralDose()`](https://r-lum.github.io/Luminescence/reference/calc_CentralDose.md),
  [`calc_MaxDose()`](https://r-lum.github.io/Luminescence/reference/calc_MinDose.md),
  [`calc_MinDose()`](https://r-lum.github.io/Luminescence/reference/calc_MinDose.md)
  or
  [`calc_FiniteMixture()`](https://r-lum.github.io/Luminescence/reference/calc_FiniteMixture.md),
  one or more lines (and corresponding labels) for the relevant results
  will be automatically drawn, unless explicitly suppressed by setting
  `line = NA`
  ([\#1452](https://github.com/R-Lum/Luminescence/issues/1452)).

#### `plot_DetPlot()`

- When operating on a list with the default setting of
  `multicore = TRUE`, the function limits the size of the parallel
  cluster to the number of list elements to process
  ([\#1258](https://github.com/R-Lum/Luminescence/issues/1258)).

- Arguments `signal.integral.min`, `signal.integral.max`,
  `background.integral.min` and `background.integral.max` have been
  replaced by `signal_integral`, `background_integral`,
  `signal_integral_Tx` and `background_integral_Tx`: each of them now
  defines a vector of channels for the respective integrals. The older
  names will still work but generate a deprecation warning
  ([\#1290](https://github.com/R-Lum/Luminescence/issues/1290)).

- The function now supports the `integral_input` argument, which can be
  set to either `"channel"` (default) and `"measurement"`. When the
  latter is used, the integrals can be specified in terms of seconds, in
  which case the function performs an automatic conversion to channels
  ([\#1396](https://github.com/R-Lum/Luminescence/issues/1396)).

#### `plot_DRTResults()`

- Argument `values` has been renamed to `object`. The older name will
  still work but generates a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

#### `plot_RLum.Analysis()`

- The ability to combine multiple plots on a single page regressed in
  v1.1.2, causing plots intended to appear side-by-side to be rendered
  on separate pages
  ([\#1247](https://github.com/R-Lum/Luminescence/issues/1247)).

#### `plot_RLum.Data.Curve()`

- The scaling of the subtitle by `cex` didn’t account of the `par.local`
  argument, thus affecting curve plots generated by
  [`plot_RLum.Analysis()`](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Analysis-method.md)
  ([\#1347](https://github.com/R-Lum/Luminescence/issues/1347)).

#### `plot_RLum.Data.Spectrum()`

- The `norm` argument is no longer limited to just `"min"` and `"max"`
  but now supports all options provided by
  [`normalise_RLum()`](https://r-lum.github.io/Luminescence/reference/normalise_RLum.md)
  ([\#1303](https://github.com/R-Lum/Luminescence/issues/1303)).

- The function now returns `NULL` (instead of producing an empty plot or
  crashing) whenever the normalisation step replaces all values with
  zeroes, which can happen if the normalisation term used is 0, for
  example when the `bg.spectrum` argument is used and `norm = "min"`
  ([\#1305](https://github.com/R-Lum/Luminescence/issues/1305)).

- Setting `log = "z"` will produce a warning if the data contains
  non-positive values (for example after background subtraction or
  normalisation) before setting those values to `NA`. This avoids
  producing infinities or NaN values that would lead to crashes for some
  plot types
  ([\#1307](https://github.com/R-Lum/Luminescence/issues/1307)).

#### `plot_FilterCombinations()`

- The interactive mode did not accept all plotting options from the
  default (non-interactive) mode (fixed in commit c27a656).

- If the function was used on a shiny server, the plot showed only after
  the app was closed (fixed in commit c27a656).

#### `plot_GrowthCurve()`

- Argument `sample` has been renamed to `object`. The older name will
  still work but generates a deprecation warning
  ([\#1434](https://github.com/R-Lum/Luminescence/issues/1434)).

#### `plot_KDE()`

- The length of the ticks for the rugs is now scaled by the size of
  dataset, so that visually the rug appears identical any dataset size
  ([\#1470](https://github.com/R-Lum/Luminescence/issues/1470); thanks
  to [@feldsparlover](https://github.com/feldsparlover) for reporting).

#### `plot_RadialPlot()`

- If the error column contains zero values, they are reset to the
  smallest between the non-zero errors in the dataset and 10-9. This
  avoids a crash when using the argument `centrality = "mean.weighted"`,
  which is the default for this function
  ([\#1314](https://github.com/R-Lum/Luminescence/issues/1314)).

- The weighted median used to compute the central values when
  `centrality = "median.weighted"` now uses the precision as weight
  (similarly to what is done for the weighted mean), while before it
  incorrectly used the error
  ([\#1323](https://github.com/R-Lum/Luminescence/issues/1323)).

#### `read_BIN2R()`

- The function could crash if called with
  [`do.call()`](https://rdrr.io/r/base/do.call.html) and some
  particularly odd inputs
  ([\#1260](https://github.com/R-Lum/Luminescence/issues/1260)).

- The function now throws an error instead of returning `NULL` when a
  file with the wrong extension is read
  ([\#1393](https://github.com/R-Lum/Luminescence/issues/1393)).

- The function will now look for files recursively if the path to a
  directory is provided
  ([\#1393](https://github.com/R-Lum/Luminescence/issues/1393)).

#### `read_Daybreak2R()`

- The function struggled with variable header lengths
  ([\#1262](https://github.com/R-Lum/Luminescence/issues/1262); thanks
  to [@andrzejbluszcz](https://github.com/andrzejbluszcz) for
  reporting).

- The function will no longer crash if the data point entries have more
  than four columns (thanks to
  [@andrzejbluszcz](https://github.com/andrzejbluszcz) for reporting).

- The import of binary `.DAT` files has been overhauled and made more
  correct; moreover, the function accepts both `.DAT` and `.dat`
  extensions for binary inputs, and supports `DataType=Command` records
  in ASCII files
  ([\#1263](https://github.com/R-Lum/Luminescence/issues/1263),
  [\#1266](https://github.com/R-Lum/Luminescence/issues/1266); thanks to
  [@andrzejbluszcz](https://github.com/andrzejbluszcz) for contributing
  code and datasets).

- Trying to import multiple files by specifying a directory name failed
  because the generated path missed a directory separator
  ([\#1264](https://github.com/R-Lum/Luminescence/issues/1264)).

#### `read_PSL2R()`

- The function now returns `NULL` instead of throwing an error if a
  directory is provided and no PSL files are found within it
  ([\#1393](https://github.com/R-Lum/Luminescence/issues/1393)).

#### `read_RF2R()`

- The function now throws an error instead of returning `NULL` if a list
  containing elements other than character strings is provided
  ([\#1393](https://github.com/R-Lum/Luminescence/issues/1393)).

#### `read_SPE2R()`

- The function now throws an error instead of returning `NULL` if the
  filename provided does not exist
  ([\#1393](https://github.com/R-Lum/Luminescence/issues/1393)).

#### `read_XSYG2R()`

- Attributes from the record level are now all included in the `@info`
  slot, as long as they do not duplicate the attributes from the curve
  level. Hence, those attributes are now available for filtering
  ([\#1239](https://github.com/R-Lum/Luminescence/issues/1239); thanks
  to [@DirkMittelstrass](https://github.com/DirkMittelstrass) for
  reporting).

- The function could crash if called with
  [`do.call()`](https://rdrr.io/r/base/do.call.html) and some
  particularly odd inputs
  ([\#1260](https://github.com/R-Lum/Luminescence/issues/1260)).

#### `remove_RLum()`

- The function used to add spurious `NULL` records when an invalid
  `record.id` was specified, which in turn could cause a crash when
  displaying the object to the terminal
  ([\#1380](https://github.com/R-Lum/Luminescence/issues/1380)).

#### `report_RLum()`

- The function could crash if called with
  [`do.call()`](https://rdrr.io/r/base/do.call.html) and some
  particularly odd inputs
  ([\#1260](https://github.com/R-Lum/Luminescence/issues/1260)).

#### `subset_SingleGrainData()`

- The function reports an helpful error instead of crashing if the given
  grains and positions table produces an empty selection
  ([\#1412](https://github.com/R-Lum/Luminescence/issues/1412)).

### Other changes

- The internal function `.normalise_curve()` received support to
  normalise by the minimum value (`"min"`), the first value (`"first"`),
  the channel length (`"intensity"`) or a positive number (e.g, 2.2).
  These new settings are automatically available to
  [`plot_RLum.Analysis()`](https://r-lum.github.io/Luminescence/reference/plot_RLum-RLum.Analysis-method.md)
  and the `plot_RLum.Data.*()` functions
  ([\#1250](https://github.com/R-Lum/Luminescence/issues/1250),
  [\#1300](https://github.com/R-Lum/Luminescence/issues/1300)).

- All the `read_*()` functions now process and validate the `file`
  argument through the same internal helper function. This allows them
  to support single and multiple files, URLs and directory paths
  ([\#1393](https://github.com/R-Lum/Luminescence/issues/1393)).

- The package no longer depends on `RcppArmadillo`. This has no visible
  impact to the user other than a small reduction in the package size
  ([\#1254](https://github.com/R-Lum/Luminescence/issues/1254)).

- The show method for an `RLum.Analysis-class` object would fail if the
  record slot contained `NULL` elements (fixed in commit f1846c5c).

- The package has now reached 100% coverage! The test-coverage workflow
  action has been updated so that any decrease in coverage will be
  marked as a failure
  ([\#548](https://github.com/R-Lum/Luminescence/issues/548)).

------------------------------------------------------------------------
