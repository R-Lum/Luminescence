#' Class `"RLum.Data.Spectrum"`
#'
#' Class for representing luminescence spectra data (TL/OSL/RF).
#'
#' @name RLum.Data.Spectrum-class
#'
#' @docType class
#'
#' @slot recordType
#' Object of class [character] containing the type of the curve (e.g. "TL" or "OSL")
#'
#' @slot curveType
#' Object of class [character] containing curve type, allowed values are
#' "measured" or "predefined"
#'
#' @slot data
#' Object of class [matrix] containing spectrum (count) values.
#' Row labels indicate wavelength/pixel values, column labels are temperature or time values.
#'
#' @slot info
#' Object of class [list] containing further meta information objects
#'
#' @note
#' The class should only contain data for a single spectra data set. For
#' additional elements the slot `info` can be used. Objects from this class are automatically
#' created by, e.g., [Luminescence::read_XSYG2R]
#'
#' @section Objects from the Class:
#' Objects can be created by calls of the form `set_RLum("RLum.Data.Spectrum", ...)`.
#'
#' @section Class version: 0.6.0
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @seealso [Luminescence::RLum-class], [Luminescence::RLum.Data-class], [Luminescence::plot_RLum]
#'
#' @keywords classes
#'
#' @examples
#' showClass("RLum.Data.Spectrum")
#'
#' ##show example data
#' data(ExampleData.XSYG, envir = environment())
#' TL.Spectrum
#'
#' ##show data matrix
#' get_RLum(TL.Spectrum)
#'
#' ##plot spectrum
#' \dontrun{
#' plot_RLum(TL.Spectrum)
#' }
#'
#' @export
setClass(
  "RLum.Data.Spectrum",
  slots = list(
    recordType = "character",
    curveType = "character",
    data = "matrix",
    info = "list"
  ),
  contains = "RLum.Data",
  prototype = list(
    recordType = NA_character_,
    curveType = NA_character_,
    data = matrix(),
    info = list()
  )
)


## as() ---------------------------------------------------------------------
##data.frame
##COERCE RLum.Data.Spectrum >> data.frame AND data.frame >> RLum.Data.Spectrum
#' as()
#'
#' for `[RLum.Data.Spectrum-class]`
#'
#' **[Luminescence::RLum.Data.Spectrum-class]**
#'
#' \tabular{ll}{
#'   **from** \tab **to**\cr
#'   `data.frame` \tab `data.frame`\cr
#'   `matrix` \tab `matrix` \cr
#'   `list` \tab `list`
#' }
#'
#' @name as
#' @aliases coerce,data.frame,RLum.Data.Spectrum-method
setAs("data.frame", "RLum.Data.Spectrum",
      function(from,to){

        new(to,
            recordType = "custom (NA)",
            curveType = NA_character_,
            data = as.matrix(from),
            info = list())
      })

setAs("RLum.Data.Spectrum", "data.frame",
      function(from){
        as.data.frame(from@data)
      })

##MATRIX
##COERCE RLum.Data.Spectrum >> matrix AND matrix >> RLum.Data.Spectrum
setAs("matrix", "RLum.Data.Spectrum",
      function(from,to){
        new(to,
            recordType = "custom (NA)",
            curveType = NA_character_,
            data = from,
            info = list())
      })

setAs("RLum.Data.Spectrum", "matrix",
      function(from){
        from@data
      })

## LIST
## COERCE RLum.Data.Spectrum >> list AND list >> RLum.Data.Spectrum
setAs("list", "RLum.Data.Spectrum",
      function(from, to){
        if (length(from) == 0)
          return(set_RLum("RLum.Data.Spectrum"))
        new(to,
            recordType = "custom (NA)",
            curveType = NA_character_,
            data = matrix(unlist(from)),
            info = list())
      })

setAs("RLum.Data.Spectrum", "list",
      function(from){
        apply(from@data, 2, list)
      })

## show() -------------------------------------------------------------------
#' @describeIn show
#' Show the structure of `RLum.Data.Spectrum` objects.
#'
#' @export
setMethod("show",
          signature(object = "RLum.Data.Spectrum"),
          function(object){

            ## Re-factored
            ## Assisted-by: Mistral Large 4-1t-a52b, 2026-12-22
            
            d <- object@data
            has_data <- length(d) > 0L
            nframes  <- if (has_data) ncol(d) else 0L
            nvals    <- if (has_data) nrow(d) else 0L
            fmt <- function(v) format(v, digits = 4, trim = TRUE)
            rng <- function(v) if (length(v) == 0L) "(empty)" else
              paste(fmt(suppressWarnings(range(v, na.rm = TRUE))), collapse = " : ")
            xr <- if (has_data)
              suppressWarnings(range(as.numeric(rownames(d)), na.rm = TRUE))
            yr <- if (has_data)
              suppressWarnings(range(as.numeric(colnames(d)), na.rm = TRUE))
            
            ## print information
            cat("\n [RLum.Data.Spectrum-class]")
            suppressWarnings(cat(.tout_field(
              label = c(
                "recordType",
                "curveType",
                "info elements",
                paste0(.tout_tree["last"], " data"),
                paste0("   ", .tout_tree["branch"], " recorded frames"),
                paste0("   ", .tout_tree["branch"], " values per frame"),
                paste0("   ", .tout_tree["branch"], " wavelength/pixel"),
                paste0("   ", .tout_tree["branch"], " time/temp."),
                paste0("   ", .tout_tree["last"], " count values")),
              value = c(
                format(object@recordType),
                format(object@curveType),
                length(object@info),
                if (has_data) paste(nrow(d), "x", ncol(d), "matrix") else "(empty)",
                nframes,
                nvals,
                rng(xr),
                rng(yr),
                paste0(rng(d), if (anyNA(d)) " (contains NA values)" else "")),
              lnb = "\n")))
            
            ## barcode of summed counts along wavelength, only on UTF-8 terminals
            if (isTRUE(l10n_info()[["UTF-8"]]) && has_data) 
              cat("\n       ", 
                  .tout_sparkline(matrixStats::rowSums2(d, na.rm = TRUE), width = 30L, 
                                 barcode = TRUE))
             
          }
)


## get_RLum() ---------------------------------------------------------------
#' @describeIn get_RLum
#' Accessor method for [Luminescence::RLum.Data.Spectrum-class] objects.
#' The argument `info.object` is optional to directly access the info elements.
#' If no info element name is provided, the raw curve data (matrix) will be
#' returned.
#'
#' @export
setMethod("get_RLum",
          signature("RLum.Data.Spectrum"),
          definition = function(object, info.object = NULL) {
              .set_function_name("get_RLum")
              on.exit(.unset_function_name(), add = TRUE)

              .validate_class(info.object, "character", null.ok = TRUE, length = 1)
              if (!is.null(info.object)) {
                if (!info.object %in% names(object@info)) {
                  .throw_error("Invalid element name, valid names are: ",
                               .collapse(names(object@info)))
                }
                unlist(object@info[info.object])
              } else {
                ## info.object not provided, return the curve data
                object@data
              }
          })


## length() -----------------------------------------------------------------
#' @rdname length
#' @return
#' - [Luminescence::RLum.Data.Spectrum-class]: the maximum time/temperature
#' value of the spectrum.
setMethod("length",
          "RLum.Data.Spectrum",
          function(x) {
          if(length(colnames(x@data)) > 0)           
            max(as.numeric(colnames(x@data)))
          else
            0
})

## bin_RLum() ---------------------------------------------------------------
#' @describeIn bin_RLum
#' Allows binning of `RLum.Data.Spectrum` data. Count values and values on the
#' x-axis are summed up; for wavelength/energy values, the mean is calculated.
#'
#' @param bin_size.col [integer] (*with default*):
#' number of channels used for each bin, e.g. `bin_size.col = 2` means that
#' two channels are aggregated (by column).
#'
#' @param bin_size.row [integer] (*with default*):
#' number of channels used for each bin, e.g. `bin_size.row = 2` means that
#' two channels are aggregated (by row).
#'
#' @note
#' The bin-size values provided in input are not checked against the number of
#' available channels, and therefore very large values may produce a single
#' sum.
#'
#' @note
#' If no row or column names are present in an `RLum.Data.Spectrum` object,
#' arbitrary names will be assigned before proceeding.
#'
#' @export
setMethod("bin_RLum", signature = "RLum.Data.Spectrum",
          function(object, bin_size.col = 1, bin_size.row = 1, ...) {
            .set_function_name("bin_RLum.Data.Spectrum")
            on.exit(.unset_function_name(), add = TRUE)

            ## Integrity checks ---------------------------------------------
            if (length(object@data) < 2) {
              return(object)
            }
            .validate_positive_scalar(bin_size.row, int = TRUE)
            .validate_positive_scalar(bin_size.col, int = TRUE)

            ##perform binning
            ##we want to be efficient, so we start
            ##with the larger object
            if(bin_size.row > bin_size.col){
              ##row binning first
              m <- .matrix_binning(object@data, bin_size = bin_size.row, bin_col = FALSE, names = "mean")
              m <- .matrix_binning(m, bin_size = bin_size.col, bin_col = TRUE, names = "groups")

            } else {
              ##column binning first
              m <- .matrix_binning(object@data, bin_size = bin_size.col, bin_col = TRUE, names = "groups")
              m <- .matrix_binning(m, bin_size = bin_size.row, bin_col = FALSE, names = "mean")

            }

            ##write back to object
            object@data <- m

            ##return object
            return(object)
          })

## normalise_RLum() --------------------------------------------------------------
#' @describeIn normalise_RLum
#' Normalise [Luminescence::RLum.Data.Spectrum-class] objects to value set via
#' the argument `norm`
#'
#' @export
setMethod(
  f = "normalise_RLum",
  signature = "RLum.Data.Spectrum",
  function(object, norm = TRUE) {
    if (norm == "intensity") {
      ## compute the channel length and assign it to `norm`, so that we can
      ## piggy-back on the code for normalisation by a scalar
      time.temp <- as.numeric(colnames(object@data))
      norm <- rep(diff(c(0, time.temp)), each = nrow(object@data))
    }
    object@data[] <- .normalise_curve(object@data[], norm = norm)
    object
  }
)
