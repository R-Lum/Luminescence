#' @title Plot function for an `RLum.Data.Image` S4 class object
#'
#' @description
#' The function provides very basic plot functionality for image data of an
#' [Luminescence::RLum.Data.Image-class] object. For more sophisticated
#' plotting, it is recommended to use more powerful packages for image processing.
#'
#' @section Supported plot types:
#'
#' **`plot.type = "plot.raster"`**
#'
#' Uses the standard plot function of R [graphics::image]. If wanted, the image
#' is enhanced using the argument `stretch` (possible values are `"hist"` and
#' `"lin"`, or `NULL` to do nothing). The argument `useRaster = TRUE` is used
#' by default, but can be set to `FALSE`.
#'
#' **`plot.type = "contour"`**
#'
#' This uses the function [graphics::contour].
#'
#' @param object [Luminescence::RLum.Data.Image-class] (**required**):
#' S4 object of class [Luminescence::RLum.Data.Image-class].
#'
#' @param frames [numeric] (*optional*):
#' indices of frames to plot. If `NULL` (default) all frames are plotted.
#'
#' @param plot.type [character] (*with default*):
#' one of `plot.raster` (default) or `contour`.
#'
#' @param par.local [logical] (*with default*):
#' whether local graphical parameters should be used for plotting. If `TRUE`
#' (default), the plot is shown in one column and one row; otherwise, global
#' parameters set via `par()` are inherited.
#'
#' @param ... further arguments and graphical parameters that will be passed
#' to the specific plot functions. Standard supported parameters are `xlim`,
#' `ylim`, `zlim`, `xlab`, `ylab`, `main`, `mtext`, `legend` (`TRUE` or `FALSE`),
#' `col`, `cex`, `axes` (`TRUE` or `FALSE`), `zlim_image` (a vector of length
#' 2 to set the range of the z-scale over different images), `stretch` (`"hist"`,
#' `"lin"` or `NULL`), `digits`, scientific (`TRUE` or `FALSE`), `useRaster`
#' (`TRUE` or `FALSE`).
#'
#' @return
#' Produces a plot.
#'
#' @note
#' The axes limits (`xlim`, `ylim`, `zlim`) work directly on the object, so
#' that regardless of the chosen limits, the image parameters can be adjusted
#' for best visibility. However, in particular for z-scale limits, this is not
#' always desirable; use `zlim_image` to maintain a particular value range over
#' a series of images.
#'
#' @section Function version: 0.3.1
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @seealso [Luminescence::RLum.Data.Image-class], [plot], [Luminescence::plot_RLum],
#' [graphics::image], [graphics::contour]
#'
#' @keywords aplot
#'
#' @examples
#' ## load example data
#' data(ExampleData.RLum.Data.Image, envir = environment())
#'
#' ## plot data
#' plot_RLum(ExampleData.RLum.Data.Image)
#'
setMethod("plot_RLum", "RLum.Data.Image", function(
  object,
  frames = NULL,
  plot.type = c("plot.raster", "contour"),
  par.local = TRUE,
  ...
) {
  .set_function_name("plot_RLum.Data.Image")
  on.exit(.unset_function_name(), add = TRUE)

  ## Integrity checks -------------------------------------------------------
  plot.type <- .validate_args(plot.type, c("plot.raster", "contour"))

  ## extract object
  object <- object@data
  if (length(dim(object)) != 3) {
    ## the object is empty or malformed
    return(NULL)
  }

# Define additional functions ---------------------------------------------
.stretch <- function(x, type = "lin"){
  if(is.null(type[1])) return(x[,,1])

  if(type[1] == "lin") {
    x <- x[,,1]
    r <- range(x)
    q <- stats::quantile(x, c(0.05, 0.95), na.rm = TRUE)

    ## consider special case for q == 0
    if(sum(q) > 0) {
      x <- (r[2] * (x - q[1])) / (q[2] - q[1])
      x[x < 0] <- r[1]
      x[x > r[2]] <- r[2]
    }
  }

  if(type[1] == "hist")
    x <- matrix(stats::ecdf(x)(x) * 255, ncol = ncol(x))

  return(x)
}

  .ticks.lab.at <- function(max.size) {
    if (max.size < 13) {
      lab <- 1:max.size
    } else {
      lab <- pretty(1:max.size, n = min(5, max.size))
      lab[lab == 0] <- 1
      lab <- lab[lab <= max.size]
      if (max.size - max(lab) > 2)
        lab <- c(lab, max.size)
    }
    ## the centre of the first and last squares are respectively at 0
    ## and 1, all others are spread linearly between these two
    at <- lab / max.size
    list(lab = lab, at = (at - at[1]) / (1 - at[1]))
  }

# Plot settings -----------------------------------------------------------
plot_settings <- modifyList(x = list(
    main = "RLum.Data.Image",
    axes = TRUE,
    xlab = "Length [px]",
    ylab = "Height [px]",
    xlim = c(1,dim(object)[1]),
    ylim = c(1,dim(object)[2]),
    zlim = range(object),
    zlim_image = NULL,
    mtext = "",
    legend = TRUE,
    useRaster = TRUE,
    stretch = "hist",
    col = c(grDevices::hcl.colors(50, palette = "Inferno")),
    cex = 1,
    digits = 1,
    scientific = TRUE
  ), val = list(...), keep.null = TRUE)
  .validate_class(plot_settings$zlim_image, c("numeric", "integer"),
                  length = 2, null.ok = TRUE, name = "'zlim_image'")
  .validate_args(plot_settings$stretch, c("hist", "lin"), null.ok = TRUE,
                 name = "'stretch'")

  ## set frames
  if(!is.null(frames)) {
    frames[1] <- max(1,min(frames))
    frames[length(frames)] <- min(dim(object)[3],max(frames))
    object <- object[,,frames,drop = FALSE]
  }

  ## enforce xlim, ylim and zlim directly here
  ## xlim, ylim
  object[] <- object[
    max(plot_settings$xlim[1], 1):min(plot_settings$xlim[2], dim(object)[1]),
    max(plot_settings$ylim[1], 1):min(plot_settings$ylim[2], dim(object)[2]),,
    drop = FALSE]

  ## zlim
  object[object <= plot_settings$zlim[1]] <- max(0,plot_settings$zlim[1])
  object[object >= plot_settings$zlim[2]] <- min(max(object),plot_settings$zlim[2])

  par.default <- .par_defaults()
  on.exit(par(par.default), add = TRUE)

  ##par setting for possible combination with plot method for RLum.Analysis objects
  if(par.local) par(mfrow=c(1,1), cex = plot_settings$cex)

  for (i in 1:dim(object)[3]) {
    x <- object[, , i, drop = FALSE]
    range_x <- range(x)
    main <- ifelse(length(plot_settings$main) == 1,
                   paste0(plot_settings$main, " #", i),
                   paste0(plot_settings$main[i]))

    if (plot.type == "plot.raster") {
      par(mar = c(4.5, 4.5, 4, 3))
      plot.fun <- graphics::image
      x <-.stretch(x, type = plot_settings$stretch)
      useRaster <- plot_settings$useRaster
    } else if (plot.type == "contour") {
      plot.fun <- graphics::contour
      x <- x[, , 1]
      useRaster <- NULL
    }
    do.call(plot.fun, list(
        x = x,
        useRaster = useRaster,
        main = main,
        axes = FALSE,
        zlim = plot_settings$zlim_image %||% range(x),
        xlab = plot_settings$xlab,
        ylab = plot_settings$ylab,
        col = plot_settings$col))
    graphics::box()

    ## axes
    if (plot_settings$axes) {
        xticks <- .ticks.lab.at(nrow(x))
        graphics::axis(side = 1, at = xticks$at, labels = xticks$lab)
        yticks <- .ticks.lab.at(ncol(x))
        graphics::axis(side = 2, at = yticks$at, labels = yticks$lab)
    }

    ## add legend
    if (plot.type == "plot.raster" && plot_settings$legend) {
        col_grad <- plot_settings$col[seq(1, length(plot_settings$col), length.out = 14)]
        slices <- seq(0,1,length.out = 15)
        par.usr <- par("usr")
        for(s in 1:(length(slices) - 1)){
          graphics::rect(
            xleft = par.usr[4] * 1.01,
            xright = par.usr[4] * 1.03,
            ybottom = slices[s],
            ytop =  slices[s + 1],
            col = col_grad[s],
            xpd = TRUE,
            border = TRUE)
        }

        text(
          x = c(par.usr[4], par.usr[4]) * 1.04,
          y = c(par.usr[3], par.usr[2]),
          labels = format(plot_settings$zlim_image %||% range_x,
                          digits = plot_settings$digits,
                          scientific = plot_settings$scientific),
          xpd = TRUE,
          cex = 0.7,
          srt = 270,
          pos = 3)
    }

    ## add mtext
    mtext(side = 3, plot_settings$mtext)
  }
})
