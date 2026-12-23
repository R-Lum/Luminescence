#' Class `"RLum.Data.Image"`
#'
#' Class for representing luminescence image data (TL/OSL/RF). Such data are
#' for example produced by function [Luminescence::read_SPE2R].
#'
#' @name RLum.Data.Image-class
#'
#' @docType class
#'
#' @slot recordType
#' Object of class [character] containing the type of the curve (e.g.
#' "OSL", "TL").
#'
#' @slot curveType
#' Object of class [character] containing curve type, allowed values
#' are measured or predefined
#'
#' @slot data
#' Object of class [array] containing image data.
#'
#' @slot info
#' Object of class [list] containing further meta information objects
#'
#' @note
#' The class should only contain data for a set of images. For additional
#' elements the slot `info` can be used.
#'
#' @section Objects from the class:
#' Objects can be created by calls of the form `set_RLum("RLum.Data.Image", ...)`.
#'
#' @section Class version: 0.6.0
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @seealso [Luminescence::RLum.Data-class], [Luminescence::plot_RLum],
#' [Luminescence::read_SPE2R], [Luminescence::read_TIFF2R]
#'
#' @keywords classes
#'
#' @examples
#' showClass("RLum.Data.Image")
#'
#' ##create empty RLum.Data.Image object
#' set_RLum(class = "RLum.Data.Image")
#'
#' @export
setClass(
  "RLum.Data.Image",
  slots = list(
    recordType = "character",
    curveType = "character",
    data = "array",
    info = "list"
  ),
  contains = "RLum.Data",
  prototype = list(
    recordType = character(),
    curveType = character(),
    data = array(),
    info = list()
  )
)

## as() ---------------------------------------------------------------------
##DATA.FRAME
##COERCE RLum.Data.Image >> data.frame AND data.frame >> RLum.Data.Image
#' as()
#'
#' for `[RLum.Data.Image-class]`
#'
#' **[Luminescence::RLum.Data.Image-class]**
#'
#' \tabular{ll}{
#'  **from** \tab **to**\cr
#'   `data.frame` \tab `data.frame`\cr
#'   `matrix` \tab `matrix`
#' }
#'
#' @name as
#' @aliases coerce,data.frame,RLum.Data.Image-method
## from data.frame ----
setAs("data.frame", "RLum.Data.Image",
      function(from,to){
        new(to,
            recordType = "custom (NA)",
            curveType = "NA",
            data = array(unlist(from), dim = c(nrow(from),ncol(from),1)),
            info = list())
      })

## to data.frame ----
setAs("RLum.Data.Image", "data.frame",
      function(from) {
        if (dim(from@data)[3] != 1) {
          stop("No viable coercion to data.frame, object contains multiple frames",
               call. = FALSE)
        }
        as.data.frame(from@data[, , 1])
      })


## from matrix   ----
setAs("matrix", "RLum.Data.Image",
      function(from,to){
        new(to,
            recordType = "custom (NA)",
            curveType = "NA",
            data = array(from, c(nrow(from), ncol(from), 1)),
            info = list())
      })

## to matrix ----
setAs("RLum.Data.Image", "matrix",
      function(from){
        if (dim(from@data)[3] != 1) {
          stop("No viable coercion to matrix, object contains multiple frames, ",
               "please convert to array instead", call. = FALSE)
        }
        from@data[, , 1, drop = TRUE]
      })

## from array ----
setAs("array", "RLum.Data.Image",
      function(from, to){
        new(to,
            recordType = "custom (NA)",
            curveType = "NA",
            data = from,
            info = list())
      })

## to array ----
setAs("RLum.Data.Image", "array",
      function(from) from@data)


## from list ----
setAs("list", "RLum.Data.Image",
      function(from, to){
        if (length(from) == 0)
          return(set_RLum("RLum.Data.Image"))

        array_list <- lapply(from, function(x) array(unlist(as.vector(x)), c(nrow(x), ncol(x), 1)))
        new(to,
            recordType = "custom (NA)",
            curveType = "NA",
            data = array(unlist(array_list),
                         c(nrow(array_list[[1]]), ncol(array_list[[1]]), length(array_list))),
            info = list())
      })

## to list ----
setAs("RLum.Data.Image", "list",
      function(from){
        num.images <- dim(from@data)[3]
        if (is.na(num.images))
          return(list())
        lapply(1:num.images, function(x) from@data[,,x])
      })

## show() -------------------------------------------------------------------
#' @describeIn show
#' Show the structure of `RLum.Data.Image` objects.
#'
#' @export
setMethod("show",
          signature(object = "RLum.Data.Image"),
          function(object){
            
            ## Re-factored
            ## Assisted-by: Mistral Large 4-1t-a52b, 2026-12-22
            d <- object@data
            dim <- dim(d)
            has_data <- length(d) > 0L
            fmt <- function(v) format(v, digits = 4, trim = TRUE)
            rng <- function(v) if (length(v) == 0L) "(empty)" else
              paste(fmt(suppressWarnings(range(v, na.rm = TRUE))), collapse = " : ")
            
            ## print information
            cat("\n [RLum.Data.Image-class]")
            suppressWarnings(cat(.tout_field(
              label = c(
                "recordType",
                "curveType",
                "info elements",
                paste0(.tout_tree["last"], " data"),
                paste0("   ", .tout_tree["branch"], " recorded frames"),
                paste0("   ", .tout_tree["branch"], " pixel per frame"),
                paste0("   ", .tout_tree["branch"], " x dimension [px]"),
                paste0("   ", .tout_tree["branch"], " y dimension [px]"),
                paste0("   ", .tout_tree["last"], " pixel value range")),
              value = c(
                format(object@recordType),
                format(object@curveType),
                length(object@info),
                if (has_data) paste(dim[1L], "x", dim[2L], "x", dim[3L], "array")
                else "(empty)",
                if (has_data) dim[3L] else 0L,
                if (has_data) dim[1L] * dim[2L] else 0L,
                if (has_data) dim[1L] else 0L,
                if (has_data) dim[2L] else 0L,
                paste0(rng(d), if (anyNA(d)) " (contains NA values)" else "")),
              lnb = "\n")))
          }
)


## get_RLum() ---------------------------------------------------------------
#' @describeIn get_RLum
#' Accessor method for [Luminescence::RLum.Data.Image-class] objects.
#' The argument `info.object` is optional to directly access the info elements.
#' If no info element name is provided, the raw image data (`array`) will be
#' returned.
#'
#' @export
setMethod("get_RLum",
          signature("RLum.Data.Image"),
          definition = function(object, info.object = NULL) {
            .set_function_name("get_RLum")
            on.exit(.unset_function_name(), add = TRUE)

            .validate_class(info.object, "character", null.ok = TRUE, length = 1)
            if (!is.null(info.object)) {
              if(info.object %in% names(object@info)){
                unlist(object@info[info.object])
              } else {
                .throw_error("Invalid element name, valid names are: ",
                             .collapse(names(object@info)))
             }
            } else {
              object@data
            }
          })


## length() -----------------------------------------------------------------
#' @rdname length
#' @return
#' - [Luminescence::RLum.Data.Image-class]: the number of frames stored in the
#' object.
setMethod("length",
          "RLum.Data.Image",
          function(x) dim(x@data)[3])


## normalise_RLum() --------------------------------------------------------------
#' @describeIn normalise_RLum
#' Normalise [Luminescence::RLum.Data.Image-class] objects to value set via
#' the argument `norm`.
#'
#' @param global [logical] (*with default): this defines whether the normalisation
#' is applied globally (same to all) or locally, in which case each frame has its
#' own normalisation. If `global = TRUE` the arguments for `norm  = 'first'` and
#' `norm = 'last'` work as expected and consider either the first or the last
#' frame for the normalisation.
#'
#'  Normalise [Luminescence::RLum.Data.Image-class] objects to value set via
#' the argument `norm`
#'
#' @export
setMethod(
  f = "normalise_RLum",
  signature = "RLum.Data.Image",
  function(object, norm = TRUE, global = TRUE) {
    ## for frames we use the last frame
    if(global) {
       if(norm == "last") {
         object@data[] <- object@data / array(
           object@data[,,dim(object@data)[3]], dim = dim(object@data))

       } else if (norm == "first") {
         object@data[] <- object@data / array(
           object@data[,,1], dim = dim(object@data))

       } else {
         object@data[] <- .normalise_curve(object@data[], norm = norm)

       }

    } else {
      object@data[] <- apply(
        object@data,
        MARGIN = 3,
        FUN = .normalise_curve,
        norm = norm)
    } ## end global

    return(object)
  })
