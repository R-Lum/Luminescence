# INTERNAL HELPER FUNCTIONS -----------------------------------------------
#+++++++++++++++++++++
#+ .set_pid()        +
#+++++++++++++++++++++
#' Set unique id of the RLum.Analysis object as parent id for each RLum.Data
#' object in the record list
#'
#' This function only applies to RLum.Analysis objects and was written for
#' performance not usability.
#'
#' @param [Luminescence::RLum.Analysis-class] (**required**):
#' input object where the function should be applied on
#'
#' @return
#' Returns the same object as the input
#'
#' @section Function version: 0.1.0
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @examples
#' ##example using self created data
#' object <- set_RLum(
#' "RLum.Analysis",
#' records = list(
#'  set_RLum("RLum.Data.Curve"),
#'  set_RLum("RLum.Data.Curve")))
#'
#' object <- .set_pid(object)
#'
#' @noRd
.set_pid <- function(object){
  object@records <-
    lapply(object@records, function(x) {
      x@.pid  <- object@.uid
      return(x)
    })

  object
}

#+++++++++++++++++++++
#+ .warningCatcher() +
#+++++++++++++++++++++

#' Catches warnings returned by a function and merges them into a single one.
#' The original return value of the function is returned. This function is
#' particularly helpful if a function returns a lot of identical warnings.
#'
#' @param expr [expression] (**required**):
#' the R expression, usually a function
#'
#' @return
#' Returns the same object as the input and throws a warning.
#'
#' @section Function version: 0.2.0
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @examples
#' f <- function() {
#'  warning("warning 1")
#'  warning("warning 1")
#'  warning("warning 2")
#'  1:10
#' }
#' print(.warningCatcher(f()))
#'
#' @noRd
.warningCatcher <- function(expr) {
  ##set variables
  warning_collector <- list()

  ##run function and catch warnings
  results <- withCallingHandlers(
    expr = expr,
    warning = function(w) {
      warning_collector <<- c(warning_collector, w$message)
      tryInvokeRestart("muffleWarning")
    }
  )

  ##set new warning messages with merged results
  if (length(warning_collector) > 0) {
    w_table <- table(as.character(unlist(warning_collector)))
    w_single <- rep(length(w_table) == 1, length(w_table))
    msg <- sprintf("%s%s%s",
                   ifelse(w_single, "", sprintf("(%d) ", 1:length(w_table))),
                   names(w_table),
                   ifelse(w_table == 1, "", sprintf(" [%d times]", w_table)))
    warning(paste(msg, collapse = "\n"), call. = FALSE)
  }
  results
}

#+++++++++++++++++++++
#+ .smoothing()      +
#+++++++++++++++++++++

#' Smooth data based on rolling means or medians
#'
#' The function allows a direct and meaningful access to the functionality of
#' `data.table::frollmean()` and `data.table::frollmedian()`. It also provides
#' an implementation of the Poisson smoother of Carter et al. (2018).
#'
#' @param x [numeric] (**required**):
#' the object for which the smoothing should be applied.
#'
#' @param k [integer] (*with default*):
#' window size for the rolling mean or median (ignored if
#' `method = "Carter_etal_2018"`).
#'
#' @param fill [numeric] (*with default*):
#' value used to pad the result so to have the same length as the input.
#'
#' @param align [character] (*with default*):
#' one of `"right"`, `"center"` or `"left"`, specifying whether the index
#' of the result should be right-aligned (default), centred, or left-aligned
#' compared to the rolling window of observations (ignored if
#' `method = "Carter_etal_2018"`).
#'
#' @param p_acceptance [numeric] (*with default*):
#' probability threshold of accepting a value to be a sample from a Poisson
#' distribution (only used for `method = "Carter_etal_2018"`). Values that
#' have a Poisson probability below the threshold are replaced by the average
#' over the four neighbouring values.
#'
#' @param method [character] (*with default*):
#' smoothing method to be applied: one of `"mean"`, `"median"` or
#' `"Carter_etal_2018"`.
#'
#' @return
#' Returns a numeric vector with smoothed values.
#'
#' @section Function version: 0.4
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)\cr
#' Marco Colombo, Institute of Geography, Heidelberg University (Germany)
#'
#' @examples
#' v <- 1:100
#' .smoothing(v)
#'
#' @noRd
.smoothing <- function(
  x,
  k = NULL,
  fill = NA,
  align = "right",
  p_acceptance = 1e-7,
  method = "mean") {
  .set_function_name(".smoothing")
  on.exit(.unset_function_name(), add = TRUE)

  .validate_positive_scalar(k, int = TRUE, null.ok = TRUE)
  if (is.array(fill) || !(length(fill) == 1 && is.na(fill)))
    .validate_class(fill, "numeric", length = 1, extra = "NA")
  .validate_args(align, c("right", "center", "left"))
  method <- .validate_args(method, c("mean", "median", "Carter_etal_2018"))
  .validate_positive_scalar(p_acceptance)

  ##set k
  if (is.null(k))
   k <- ceiling(length(x) / 100)

  ##smooth data
  switch(method,
  mean = {
    data.table::frollmean(x, n = k, fill = fill, align = align)
  },
  median = {
    data.table::frollmedian(x, n = k, fill = fill, align = align)
  },
  Carter_etal_2018 = {
    ## Code derived with corrections and improvements from the supplementary
    ## materials of Carter et al. (2018)
    ## https://doi.org/10.1016/j.radmeas.2018.05.010

    ## Poisson probability of sample counts
    ## We operate on logged values to avoid overflow that would happen with
    ## the naive formulation `exp(-mx) * mx^x / factorial(x)`
    mx <- mean(x, na.rm = TRUE)
    prob <- exp(-mx + x * log(mx) - lfactorial(x))

    ## remove counts with probability below the acceptance threshold
    ## so they are not considered when averaging over the neighbours
    na.idx <- prob < p_acceptance
    x[na.idx] <- NA
    if (all(is.na(x)))
      .throw_error("'p_acceptance' rejects all counts, set it to a smaller value")

    ## average over four neighbours: we set "n = 5" instead of "n = 4" because
    ## we want to include the 2 neighbours to the left and the 2 on the right,
    ## but the window size also counts the element itself; this is not a
    ## problem, as we use the rolling mean only for elements that we have set
    ## to NA just above, and they don't have a value to contribute to the mean
    x[na.idx] <- data.table::frollmean(x, n = 5, align = "center",
                                       fill = fill, na.rm = TRUE)[na.idx]
    round(x)
  })
}

#' Computation of a weighted median
#'
#' @param x [numeric] (**required**):
#' Values whose weighted median is to be computed.
#'
#' @param w [numeric] (**required**):
#' Weights to use for elements of `x`.
#'
#' @param na.rm [logical] (*with default*):
#' Whether `NA` values in `x` should be removed before the computation.
#'
#' @return
#' A numeric value corresponding to the weighted median of the input vector.
#'
#' @noRd
.weighted.median <- function(x, w, na.rm = FALSE) {
  ## based on limma::weighted.median
  if (na.rm) {
    keep.idx <- !is.na(x)
    x <- x[keep.idx]
    w <- w[keep.idx]
  }
  ox <- order(x)
  x <- x[ox]
  w <- w[ox]
  p <- cumsum(w) / sum(w)
  if (any(is.nan(p)))
    return(NA_real_)
  n <- sum(p < 0.5)
  if (p[n + 1] > 0.5)
    return(x[n + 1])
  (x[n + 1] + x[n + 2]) / 2
}

#++++++++++++++++++++++++++++++
#+ Curve normalisation        +
#++++++++++++++++++++++++++++++

#' Curve normalisation
#'
#' Details on the normalisation methods are specified in
#' [Luminescence::plot_RLum,RLum.Data.Curve-method].
#'
#' The function assumes that `NA` or other invalid values have already been
#' removed by the caller function, and that the `norm` option has already
#' been validated.
#'
#' @param data [numeric], [matrix] (**required**):
#' the curve data to be normalised.
#'
#' @param norm [logical] [character] (**required**):
#' if logical, whether curve normalisation should occur; alternatively, one
#' of `"max"` (used with `TRUE`), `"min"`, `"first"`, `"last"`, `"huot"`,
#' or a positive number (e.g., 2.2; here it can also be a vector of the same
#' length as `data` to support the `"intensity"` option).
#'
#' @noRd
.normalise_curve <- function(data, norm) {
  ## early return if no normalisation is requested
  if (isFALSE(norm)) {
    return(data)
  }

  if (inherits(norm, "numeric")) {
    data <- data / norm
  }
  else if (norm == "max" || isTRUE(norm)) {
    data <- data / max(data, na.rm = TRUE)
  }
  else if (norm == "last") {
    data <- data / data[length(data)]
  }
  else if (norm == "first") {
    data <- data / data[1]
  }
  else if (norm == "min") {
    data <- data / min(data, na.rm = TRUE)
  }
  else if (norm == "huot") {
    bg <- median(data[floor(length(data) * 0.8):length(data)], na.rm = TRUE)
    data <- (data - bg) / max(data - bg, na.rm = TRUE)
  }

  ## check for Inf and NA
  if (any(is.infinite(data)) || anyNA(data)) {
    data[is.infinite(data) | is.na(data)] <- 0
    .throw_warning("Curve normalisation produced Inf/NaN values, ",
                   "values replaced by 0")
  }

  data
}

#++++++++++++++++++++++++++++++
#+ LxTx error calculation     +
#++++++++++++++++++++++++++++++

#' Calculation of the `Lx/Tx` error
#'
#' Calculates the `Lx/Tx` error according Galbraith (2014).
#'
#' @param LnLxTnTx [data.frame] (**required**): containing columns
#'        `Net_LnLx`, `Net_TnTx`, `Net_LnLx.Error`, `Net_TnTx.Error`.
#' @param sig0 [numeric] (**required**): extra error component to be added
#'        to the final `Lx/Tx` error value (e.g., instrumental error).
#' @param digits [integer] (**required**): round numbers to the specified
#'        digits. If set to `NULL`, no rounding occurs.
#'
#' @noRd
.calculate_LxTx_error <- function(LnLxTnTx, sig0, digits) {

  ## extract fields from the data.frame
  LnLx <- LnLxTnTx$Net_LnLx
  TnTx <- LnLxTnTx$Net_TnTx
  LnLx.Error <- LnLxTnTx$Net_LnLx.Error
  TnTx.Error <- LnLxTnTx$Net_TnTx.Error

  ## calculate Ln/Tx
  LxTx <- LnLx / TnTx
  if (is.nan(LxTx)) LxTx <- 0

  ## calculate Ln/Tx error
  LxTx.relError <- sqrt((LnLx.Error / LnLx)^2 + (TnTx.Error / TnTx)^2)
  LxTx.Error <- abs(LxTx * LxTx.relError)
  if (is.nan(LxTx.Error)) LxTx.Error <- 0

  ## add an extra component of error
  LxTx.Error <- sqrt(LxTx.Error^2 + (sig0 * LxTx)^2)

  ## combined values
  res <- cbind(LnLxTnTx, LxTx, LxTx.Error)
  if (!is.null(digits)) {
    res[1, ] <- round(res[1, ], digits = digits)
  }

  res
}

#++++++++++++++++++++++++++++++
#+ Scientific axis annotation +
#++++++++++++++++++++++++++++++

#' Bored of the 1e10 notation of large numbers in R? Already tried to force
#' R to produce more fancy labels? Worry not, fancy_scientific() (written by
#' Jack Aidley) is at your help!
#'
#' Source:
#' [http://stackoverflow.com/questions/11610377/how-do-i-change-the-formatting-of-numbers-on-an-axis-with-ggplot]()
#'
#' @param l [numeric] (**required**):
#' a numeric vector, i.e. the labels that you want to add to your plot
#'
#' @return
#' Returns an expression
#'
#' @section Function version: 0.1.0
#'
#' @author
#' Jack Aidley
#'
#' @examples
#' plot(seq(1e10, 1e20, length.out = 10),
#'      1:10,
#'      xaxt = "n")
#'
#' axis(1, at = axTicks(1),
#'      labels = fancy_scientific(axTicks(1)))
#'
#' @noRd
fancy_scientific <- function(l) {
  # turn in to character string in scientific notation
  l <- format(l, scientific = TRUE)
  # quote the part before the exponent to keep all the digits
  l <- gsub("^(.*)e", "'\\1'e", l)
  # turn the 'e+' into plotmath format
  l <- gsub("e", "%*%10^", l)
  # remove plus sign
  l <- gsub("\\+", "", l)
  # return this as an expression
  parse(text=l)
}

#'Add fancy log axis with minor ticks the fancy axis labelling
#'
#' @param side [numeric] (**required**):
#' side of the plot where the axis is to be drawn.
#'
#' @param ... extra arguments to be passed to [graphics::axis]. `at` and
#' `labels` are pre-defined and cannot be modified.
#'
#' @return
#' Returns fancy log axis.
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#'@examples
#'y <- c(0.1, 0.001, 0.0001)
#'plot(1:length(y), y, yaxt = "n", log = "y")
#'.add_fancy_log_axis(side = 2, las = 1)
#'
#'@noRd
.add_fancy_log_axis <- function(side, ...){
  ## do nothing if it would cause an error
  if(!(par()$xlog && any(c(1,3) %in% side[1])) && !(par()$ylog && any(c(2,4) %in% side[1])))
    return(NULL)

  ## get current axis ticks and get exponent
  ticks <- graphics::axTicks(side, log = TRUE)
  ticks <- unique(floor(log10(ticks)))
  minor_ticks <- vapply(ticks, function(x) {
      seq(10^(x-1),10^x, length.out = 10)[-10]
  }, numeric(9))

  ## add minor ticks
  graphics::axis(
    side,
    at = as.numeric(minor_ticks),
    lwd.ticks = 0.5,
    tcl = -0.35,
    labels = FALSE)

  ## add main axis
    ## remove settings we set
    args <- list(...)
    args$side <- NULL
    args$at <- NULL
    args$labels <- NULL

  ## call the axis
  do.call(what = graphics::axis, args = c(
    list(side = side,
    at = 10^ticks,
    labels = fancy_scientific(10^ticks)),
    args))
}

#' Add text with a background box to an existing plot
#'
#' @param label [character] (**required**):
#' The text to be written.
#'
#' @param bg [character], [numeric] (*with default*):
#' Background colour. If `NA`, no background box is drawn.
#'
#' @inheritParams base::text
#'
#' @noRd
.text_with_bg <- function(x, y, label, col = "black", bg = NA,
                          pos = NULL, cex = 1, ...) {
  switch(as.character(pos %||% 0),
         "1" = { xjust <- 0.5; yjust <- 1.0 },
         "2" = { xjust <- 1.0; yjust <- 0.5 },
         "3" = { xjust <- 0.5; yjust <- 0.0 },
         "4" = { xjust <- 0.0; yjust <- 0.5 },
         { xjust <- 0.5; yjust <- 0.5 })
  legend(x, y, label, col = col, bg = bg, box.col = NA, cex = cex,
         xjust = xjust, yjust = yjust, x.intersp = -0.5, y.intersp = -0.15, ...)
}

#' Retrieve graphical parameters
#'
#' @return
#' A list of graphical parameters that can be restored, with the following
#' exceptions:
#' - The `pin` parameter is removed because at times (for example, when a pdf
#' file with too small size is used) it can become negative, and restoring it
#' would throw an error.
#' - The `new` parameter is set to `FALSE` because calling `par()` with no
#' graphical device open will set `par("new")` to `TRUE`, which is not what
#' we want to restore, as otherwise the next plot may accidentally overwrite
#' the previous one.
#' - The `usr` parameter is removed so that additional plot elements can be
#' added afterwards using the axis scale of the plot. If we restore that, the
#' axis would range to the default 0-1 interval.
#'
#' @noRd
.par_defaults <- function() {
  pars <- par(no.readonly = TRUE)
  pars$pin <- NULL
  pars$new <- FALSE
  pars$usr <- NULL
  pars
}

#' Remove rows containing infinite values
#'
#' @param data [data.frame] (**required**):
#' Input data set.
#'
#' @return
#' The data set with rows containing infinite values removed.
#'
#' @noRd
.rm_inf_rows <- function(data) {
  inf.idx <- unique(unlist(lapply(data, function(x) which(is.infinite(x)))))
  num.inf <- length(inf.idx)
  if (num.inf > 0) {
    .throw_warning(sprintf("%d Inf value%s removed from data set", num.inf,
                           ifelse(num.inf > 1, "s", "")))
    data <- data[-inf.idx, , drop = FALSE]
  }
  data
}

#' Convert position keywords into summary placement coordinates
#'
#' @param pos [numeric] or [character] (**required**) Position coordinates
#'        or keyword (one of "topleft", "top", "topright", "left", "center",
#'        "right", "bottomleft", "bottom", "bottomright").
#' @param xlim [numeric] (**required**) The x-axis limits.
#' @param ylim [numeric] (**required**) The y-axis limits.
#'
#' @return
#' A list of two elements: `pos` and `adj`.
#'
#' @noRd
.get_keyword_coordinates <- function(pos, xlim, ylim) {
  adj <- NA
  if (missing(pos)) {
    pos <- c(xlim[1], ylim[2])
    adj <- c(0, 1)
  } else if (length(pos) == 2) {
    pos <- pos
    adj <- c(0, 1)
  } else if (pos[1] == "topleft") {
    pos <- c(xlim[1], ylim[2])
    adj <- c(0, 1)
  } else if (pos[1] == "top") {
    pos <- c(mean(xlim), ylim[2])
    adj <- c(0.5, 1)
  } else if (pos[1] == "topright") {
    pos <- c(xlim[2], ylim[2])
    adj <- c(1, 1)
  } else if (pos[1] == "left") {
    pos <- c(xlim[1], mean(ylim))
    adj <- c(0, 1)
  } else if (pos[1] == "center") {
    pos <- c(mean(xlim), mean(ylim))
    adj <- c(0.5, 1)
  } else if (pos[1] == "right") {
    pos <- c(xlim[2], mean(ylim))
    adj <- c(1, 1)
  }else if (pos[1] == "bottomleft") {
    pos <- c(xlim[1], ylim[1])
    adj <- c(0, 0)
  } else if (pos[1] == "bottom") {
    pos <- c(mean(xlim), ylim[1])
    adj <- c(0.5, 0)
  } else if (pos[1] == "bottomright") {
    pos <- c(xlim[2], ylim[1])
    adj <- c(1, 0)
  }

  list(pos = pos, adj = adj)
}

#' Convert font-style keyword to integer.
#'
#' @param style [character] (**required**):
#' One of "normal", "bold", "italic" or "bold italic".
#'
#' @return
#' An integer specifying the font to use (see the `font` entry in `?par`).
#'
#' @noRd
.font_style <- function(style) {
  match(style, c("normal", "bold", "italic", "bold italic"))
}


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+ Statistical Summary for Plot functions
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' Create Statistical Summary Character Vector for Plot functions
#'
#' This function automatically generates the statistical summary text for the
#' plot functions within the package.
#'
#' @param summary [list] (**required**):
#' a list of lists, as produced by `calc_Statistics()`.
#'
#' @param keywords [character] (*with default*):
#' keywords supported by function `calc_Statistics()`.
#'
#' @param digits [numeric] (*with default*):
#' number of digits used in rounding the results.
#'
#' @param sep [character] (*with default*):
#' separator used between each keyword found.
#'
#' @param prefix [character] (*with default*):
#' prefix to add to the string.
#'
#' @param suffix [character] (*with default*):
#' suffix to add to the string.
#'
#' @section Function version: 0.1.0
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)\cr
#' Marco Colombo, Institute of Geography, Heidelberg University (Germany)
#'
#'@noRd
.create_StatisticalSummaryText <- function(
  summary,
  keywords = NULL,
  digits = 2, #allow for different digits
  sep = " \n ",
  prefix = "",
  suffix = ""
) {
  ## loop over all keywords provided
  l <- lapply(keywords, function(k) {
    if (!nzchar(k))
      return(NULL)

    ## strip the prefix if necessary
    keywords_prefix <- "unweighted"
    k_strip <- unlist(strsplit(k, split = "$", fixed = TRUE))
    if (length(k_strip) > 1) {
      keywords_prefix <- k_strip[1]
      k_strip <- k_strip[2]
    }

    ## return early if the keyword cannot be found
    value <- summary[[keywords_prefix]][[k_strip]]
    if (is.null(value))
      return(NULL)

    ## improve label appearance
    k_out <- k_strip
    k_out <- gsub("in.2s", "in 2 sigma", k_out, fixed = TRUE)
    k_out <- gsub("(.*)\\.weighted$", "weighted \\1", k_out)
    k_out <- gsub("(.*)\\.abs$", "\\1", k_out)
    k_out <- gsub("(.*)\\.rel$", "rel. \\1", k_out)

    ## construct string and append the % sign to the relative measures
    paste0(k_out, " = ", round(value, digits),
           if (k_strip %in% c("sd.rel", "sd.rel.weighted",
                              "se.rel", "se.rel.weighted", "in.2s")) " %")
  })

  ##remove NULL entries
  l <- .rm_NULL_elements(l)

  ##construct final call
  paste0(prefix, paste(unlist(l), collapse = sep), suffix)
}

#++++++++++++++++++++++++++++++
#+ Unlist RLum               +
#++++++++++++++++++++++++++++++
#'
#' Recursive unlisting of lists until the first element in the list
#' is something other than a list. This function helps to get rid of nested
#' lists. The function stops running if a single level list is reached.
#'
#' @param x [list] (**required**): list with lists
#'
#' @return
#' A list with only one level left.
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @examples
#' a <- list(b = list(c = list("test")))
#' .unlist_RLum(a)
#'
#' @noRd
.unlist_RLum <- function(x){
  stopifnot(is.list(x))

  if (length(x) == 0 || !inherits(x[[1]], "list"))
    return(x)

  .unlist_RLum(unlist(x, recursive = FALSE))
}

#++++++++++++++++++++++++++++++
#+ .rm_nonRLum                +
#++++++++++++++++++++++++++++++
#' @title Removes all non-RLum objects from list
#'
#' @description
#' Removes all non-RLum objects from a list supposed to consist only of
#' [Luminescence::RLum-class] objects.
#' As an internal function, the function is rather unforgiving, no further
#' checks are applied.
#'
#' @param x [list] (**required**): list
#'
#' @param class [character] (*with default*):
#' class of elements to keep, by default [Luminescence::RLum-class].
#'
#' @return
#' A list containing only objects of the specified class.
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @examples
#' x <- c(list(set_RLum("RLum.Analysis"), set_RLum("RLum.Analysis")), 2)
#' .rm_nonRLum(x)
#'
#' @noRd
.rm_nonRLum <- function(x, class = "RLum") {
  x[vapply(x, inherits, logical(1), class)]
}

#++++++++++++++++++++++++++++++
#+ .rm_NULL                   +
#++++++++++++++++++++++++++++++
#' @title Removes all NULL elements from list
#'
#' @param x [list] (**required**): list
#'
#' @return
#' A without `NULL` elements, can be empty.
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @examples
#' l <- list("a", NULL)
#' .rm_NULL_elements(l)
#'
#' @noRd
.rm_NULL_elements <- function(x){
  x[vapply(x, is.null, logical(1))] <- NULL
  x
}

#++++++++++++++++++++++++++++++
#+ .rm_unnamed_elements       +
#++++++++++++++++++++++++++++++
#' @title Removes all unnamed elements from a list
#'
#' @param x [list] (**required**): list
#'
#' @return
#' A list without `NULL` elements, can be empty.
#'
#' @author
#' Marco Colombo, Institute of Geography, Heidelberg University (Germany)
#'
#' @examples
#' l <- list(a1 = "a", a2 = NULL, 3, 4)
#' .rm_unnamed_elements(l)
#'
#' @noRd
.rm_unnamed_elements <- function(x) {
  nm <- names(x)
  if (is.null(nm)) return(NULL)
  x[nzchar(nm)]
}

#++++++++++++++++++++++++++++++
#+ .matrix_binning            +
#++++++++++++++++++++++++++++++
#' @title Efficient binning of matrices
#'
#' @description
#' This function allows efficient binning of matrices including
#' row and column name handling. Internally, the function uses [rowsum],
#' means the binning is always applied on the rows. For column binning the function
#' internally transposes the matrix first
#'
#' @param m [matrix] (**required**): the matrix uses the base function [rowsum]
#'
#' @param bin_size [integer] (*with default*): bin size
#'
#' @param bin_col [logical] (*with default*): applies the binning on the columns instead of the
#' rows. If you want to perform binning on rows and columns, you have to call this function twice.
#'
#' @param names [character] (*with default*): the handling of the row and column names. The default
#' `NULL` removes the column and row names. Other allowed input is: `'groups'` this uses the group
#' name, e.g., the last time value of a group, `'mean'` this calculates the mean value of a group,
#' `'sum'` to sum-up groups and you can provide any other value which will then be recycled throughout.
#' For example: `c('row1', 'row2')`.
#'
#' @return
#' A matrix.
#'
#' @note
#' Row and column names are transformed to numeric and also summed up; this
#' is not a bug, but a feature.
#'
#' @section Function version: 0.1.2
#'
#' @author
#' Sebastian Kreutzer, IRAMAT-CRP2A, UMR 5060, CNRS - Université Bordeaux Montaigne (France)\cr
#'
#' @examples
#'  m <- matrix(data = c(rep(1:20,each = 20)), ncol = 10, nrow = 20)
#'  rownames(m) <- 1:nrow(m)
#'  colnames(m) <- 1:ncol(m)
#'
#' .matrix_binning(m, bin_size = 4)
#'
#' @noRd
.matrix_binning <- function(
  m,
  bin_size = 1,
  bin_col = FALSE,
  names = NULL) {
  .set_function_name(".matrix_binning")
  on.exit(.unset_function_name(), add = TRUE)

  #@ The only check
  .validate_class(m, "matrix")

  ## ensure row/column names are present
  if (is.null(rownames(m)))
    rownames(m) <- 1:nrow(m)
  if (is.null(colnames(m)))
    colnames(m) <- 1:ncol(m)

  ## transpose in column mode
  if(bin_col) m <- t(m)

  ## binning calculation
  ##set groups
  ##with the correction in the 2nd line we
  ##get rid potential problems
  groups <- rep(1:nrow(m), each = bin_size)[1:nrow(m)]

  ##row binning (thats all)
  temp_m <- rowsum(m, group = groups)

  ## Correct names
  if(!is.null(names[1])){
    if(names[1] == "groups"){
      ##get rownames correct (it is the end of each bin)
      row_names <- rownames(m)[which(diff(groups) != 0)]

      ##correct last value
      if(length(row_names) < nrow(m))
        row_names <- c(row_names,rownames(m)[nrow(m)])

    }else if(names[1] == "mean"){
      groups <- rep(1:nrow(m), each = bin_size)[1:nrow(m)]
      row_names <- as.numeric(rownames(m))
      row_names <- tapply(X = row_names, INDEX = groups, FUN = mean)

    }else if(names[1] == "sum"){
      row_names <- rowsum(as.numeric(rownames(m)), group = groups)

    }else{
      row_names <- names
    }

    ##reset rownames and make sure it fits the length
    rownames(temp_m) <- rep_len(row_names, nrow(temp_m))

  }else{
    rownames(temp_m) <- NULL
  }

  ## re-transpose in column mode
  if(bin_col) temp_m <- t(temp_m)

  ## return
  temp_m
}

#++++++++++++++++++++++++++++++
#+ .calc_HPDI                +
#++++++++++++++++++++++++++++++
#' @title Calculates Highest Probability Density Interval
#'
#' @description
#' This function provides a convenient  method to calculate the highest
#' probability density intervals for sets of data.
#' Currently it follows roughly the idea of what is implemented
#' in `coda` and `hdrcde`. If the result has more than one peak,
#' also this is shown, therefore the output is a matrix
#'
#' @param object [numeric] (**required**): numeric object with input data
#'
#' @param prob [numeric] (*with default*): sets aimed probability interval
#'
#' @param plot [logical] (*with default*): enable/disable the plot output.
#'
#' @param ... further arguments passed to [stats::density]
#'
#' @return
#' A matrix with HPDI.
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)
#'
#' @references
#' Hyndman, R.J., 1996. Computing and Graphing Highest Density Regions.
#' The American Statistician 50, 120–8. \doi{10.2307/2684423}
#'
#' @examples
#' x <- stats::rnorm(100)
#' .calc_HPDI(x)
#'
#' @noRd
.calc_HPDI <- function(object, prob = 0.95, plot = FALSE, ...){
  ##estimate density
  dens <- stats::density(object, ...)
  diff <- diff(dens$x[1:2])

  ##calculate probabilities
  m <- cbind(matrix(c(dens$x, dens$y), ncol = 2), dens$y * diff)
  o <- order(m[, 3], decreasing = TRUE)
  m_ind <- which(cumsum(m[o, 3]) <= prob)
  thres <- suppressWarnings(min(m[o, 2][m_ind]))

  ##get peaks
  peaks_id <- which(abs(diff((m[,2] - thres) > 0)) == 1)

  ##calculate HPDI
  HPDI <- matrix(NA, ncol = 2, nrow = 1)
  if (length(peaks_id) > 0)
    HPDI <- matrix(m[peaks_id,1], ncol = 2)

  colnames(HPDI) <- c("lower", "upper")
  attr(HPDI, "Probability") <- prob

  if(plot){
    plot(dens, main = "HPDI (control plot)")
    abline(h = thres, lty = 2)
    if (length(peaks_id) > 0) {
      for(i in seq(1,length(peaks_id),2)) {
        lines(x = m[peaks_id[i]:peaks_id[i + 1], 1],
              y = m[peaks_id[i]:peaks_id[i + 1], 2], col = "red")
      }
    }
  }

  HPDI
}

#++++++++++++++++++++++++++++++
#+ .download_file             +
#++++++++++++++++++++++++++++++
#' @title Internal file download handler
#'
#' @description
#' For file imports using function commencing with `read_` the file download
#' was inconsistent and surprisingly error-prone. This function should
#' keep the callers more consistent.
#'
#' @param url [character] (**required**):
#' URL to download.
#'
#' @param destfile [character] (*with default*):
#' filename where the content of the URL should be saved into. By default, a
#' temporary file will be used.
#'
#' @param verbose [logical] (*with default*):
#' enable/disable output to the terminal.
#'
#' @return
#' Returns the file path of the downloaded file, or `NULL` if `url` is not
#' valid, or `NA` in case of failure during download.
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, LIAG - Institute for Applied Geophysics (Germany)\cr
#' Marco Colombo, Institute of Geography, Heidelberg University (Germany)
#'
#' @examples
#' ## returns NA (no valid URL detected)
#' .download_file(url = "teststs")
#' .download_file(url = "https://")
#' .download_file(url = "_https://github.com/")
#'
#' ## attempts download
#' .download_file("https://raw.githubusercontent.com/R-Lum/rxylib/master/NEWS.md")
#'
#'@noRd
.download_file <- function(
    url,
    destfile = tempfile(),
    verbose = TRUE
) {
  ## detect and extract url after removing possible whitespace
  url <- trimws(url)
  pattern <- "^https?\\:\\/\\/.+"
  if (!grepl(pattern, url, perl = TRUE)) {
    return(NULL)
  }

    ## status reports
    if (verbose) {
      .throw_message("Downloading ", url, " ... ",
                     appendLF = FALSE, error = FALSE)
    }

    fail.msg <- function(w) {
      if (verbose)
        message("FAILED")
      NA
    }
    ## use internal download
    t <- tryCatch(
      expr = download.file(
        url = url,
        destfile = destfile,
        quiet = TRUE,
        mode = "wb", ## this is needed for Windows otherwise the download does not work
        cacheOK = FALSE,
        method = "auto"),
      warning = fail.msg,
      error = fail.msg)

  out_file_path <- NA
  if (!is.na(t) && t == 0) {
      if (verbose)
        message("OK ", appendLF = TRUE)
      out_file_path <- destfile
  }

  ## return file path
  out_file_path
}

#' @title Set/unset the function name for error/warning reporting
#'
#' @description
#' These utilities allow more precise error reporting from `.throw_error()`,
#' `.throw_warning()` and `.throw_message()`. They must be called exactly once
#' if the function calls one of the `.throw_*()` or `.validate_*()` functions.
#'
#' @details
#' The `.LuminescenceEnv` package environment stores a list (`fn_stack`)
#' that is used to store the stack of function calls currently executing.
#' The stack is at the beginning an empty list, but whenever a function is
#' called, that function add its own name to it via `.set_function_name()`.
#' Conversely, when the function returns, it clears the top of the stack
#' via `.unset_function_name()`.
#'
#' In order to maintain the stack in a consistent state, it is important that
#' each call to `.set_function_name()` is accompanied by a corresponding call
#' to `.unset_function_name()`. As the stack must be updated also when a
#' function (or any of its callees) encounters an error, the calls to
#' `.unset_function_name()` must be delegated to `on.exit(..., add = TRUE)`.
#'
#' Therefore, it is suggested to put these two lines at the very beginning
#' of each function (if any of the throwing/validating functions is used):
#'
#'   .set_function_name("name_of_the_function")
#'   on.exit(.unset_function_name(), add = TRUE)
#'
#' @param name [character] (**required**): the name of the function
#'
#' @noRd
.set_function_name <- function(name) {
  .LuminescenceEnv$fn_stack[length(.LuminescenceEnv$fn_stack) + 1] <- name
}

#' @rdname .set_function_name
#' @noRd
.unset_function_name <- function() {
  .LuminescenceEnv$fn_stack[length(.LuminescenceEnv$fn_stack)] <- NULL
}

#'@title Throws a Custom Tailored Error Message
#'
#'@param ... the error message to throw
#'
#'@noRd
.throw_error <- function(...) {
  top.idx <- length(.LuminescenceEnv$fn_stack)
  stop("[", .LuminescenceEnv$fn_stack[[top.idx]], "()] ", ..., call. = FALSE)
}

#'@title Throws a Custom Tailored Warning Message
#'
#'@param ... the warning message to throw
#'
#'@noRd
.throw_warning <- function(...) {
  top.idx <- length(.LuminescenceEnv$fn_stack)
  warning("[", .LuminescenceEnv$fn_stack[[top.idx]], "()] ", ..., call. = FALSE)
}

#'@title Throws a Custom Tailored Message
#'
#' @param ... the message to throw
#' @param error Whether the message should be preceded by "Error:" (`TRUE` by
#' default).
#'
#'@noRd
.throw_message <- function(..., error = TRUE) {
  top.idx <- length(.LuminescenceEnv$fn_stack)
  message("[", .LuminescenceEnv$fn_stack[[top.idx]], "()] ",
          if (error) "Error: ", ...)
}

#' @title Throws a deprecation warning
#'
#' @param old Old argument names.
#' @param new New argument names.
#' @param since Release when the deprecation happened.
#' @param throw.error [logical] (*with default*): whether an error should be
#'        thrown instead of a warning (`FALSE` by default)
#'
#' @noRd
.deprecated <- function(old, new, since, throw.error = FALSE) {
  msg <- paste0(.collapse(old, last_sep = " and "),
                 if (length(old) > 1) " were " else " was ", "deprecated",
                 paste0(" in v", since),
                 ", use ", .collapse(new, last_sep = " and "), " instead")
  .error_or_warning(msg, throw.error = throw.error)
}

#' @title Silence Output and Warnings during Tests
#'
#' @description
#' This is helpful so that during tests the terminal is not filled up by
#' the output from the function tested, which is often left intentionally
#' verbose to facilitate the coverage analysis.
#'
#' This was originally defined in `tests/testthat/setup.R`, but unfortunately
#' that file is not sourced by `covr::file_coverage()` (as opposed to what
#' happens with `testthat::test_file()` and `covr::package_coverage()`),
#' which makes it harder to work iteratively with it.
#'
#' @param expr [expression] an R expression (often a function, but can be
#'        any amount of code) the output of which needs to be silenced
#'
#' @examples
#' SW({
#'   template_DRAC(preset = "DRAC-example_quartz")
#' })
#'
#' @noRd
SW <- function(expr) {
  capture.output(suppressMessages(suppressWarnings(expr)))
}

#' @title Retrieve the name of the variable used as first argument
#'
#' @param idx [integer] (*with default*):
#' Index of the argument to use to retrieve the name.
#'
#' @noRd
.first_argument <- function(idx = 1) {
  sprintf("'%s'", all.vars(match.call(sys.function(sys.parent()),
                                      sys.call(sys.parent())))[idx])
}

#' @title Throw an error or a warning based on a condition
#'
#' @noRd
.error_or_warning <- function(msg, throw.error) {
  if (throw.error)
    .throw_error(msg)
  .throw_warning(msg)
}

#' @title Throw an error or a message based on a condition
#'
#' @noRd
.error_or_message <- function(msg, throw.error) {
  if (throw.error)
    .throw_error(msg)
  .throw_message(msg)
}

#' @title Validate a character argument from a list of choices
#'
#' @description
#' This is inspired by [base::match.arg], but it has a more user-friendly
#' error message as it reports the exact name of the argument that is being
#' validated. This function always requires the choices to be specified: this
#' better fits with the current state of the Luminescence package, which only
#' rarely lists all choices in the formal function arguments, so
#' [base::match.arg] would have very limited use.
#'
#' @param arg [character] (**required**): variable to validate.
#' @param choices [character] (**required**): vector of candidate values.
#' @param null.ok [logical] (*with default*): whether a `NULL` value should be
#'        considered valid (`FALSE` by default).
#' @param name [character] (*with default*): variable name to report in case
#'        of error; if specified, it's reported as is (so, it may need to be
#'        quoted by the caller); otherwise, it's inferred from the name of the
#'        variable tested and reported with quotes.
#' @param extra [character] (*with default*): additional choice to be reported
#'        after the valid choices and preceded by "or". If `null.ok = TRUE`,
#'        the text reported is automatically set to `"or NULL"`, otherwise it
#'        will take the form `"or {extra}"`.
#'
#' @return
#' The validated choice (may be `NULL` if `arg = NULL` and `null.ok = TRUE`).
#' If `arg` contains multiple elements, only the first matching one will be
#' returned.
#'
#' @noRd
.validate_args <- function(arg, choices, null.ok = FALSE,
                           name = NULL, extra = NULL) {

  if (is.null(arg) && null.ok)
    return(NULL)

  ## `arg` will have multiple values when the available choices are listed
  ## in the function's formal arguments: in that case all elements in `arg`
  ## are also in `choices` and we return the first one
  if (length(arg) > 1L && inherits(arg, "character")) {
    if (all(arg %in% choices))
      return(arg[1L])

    ## we throw an error to catch cases when the formal arguments are
    ## changed but `choices` has not been updated
    .throw_error(name %||% .first_argument(),
                 " contains multiple values but not all of them match 'choices'")
  }

  ## additional text to append after the valid choices to account for
  ## extra options that cannot be validated or for NULL
  choices.extra <- c(sQuote(choices, q = FALSE), extra)
  if (null.ok)
    choices.extra <- c(choices.extra, "NULL")

  idx.match <- tryCatch(pmatch(arg, choices, nomatch = 0L, duplicates.ok = TRUE),
                        error = function(e) 0L)
  if (all(idx.match == 0L))
    .throw_error(name %||% .first_argument(), " should be one of ",
                 .collapse(choices.extra, quote = FALSE, last_sep = " or "))
  idx <- idx.match[idx.match > 0L][1]
  choices[idx]
}

#' @title Validate an argument from a list of classes
#'
#' @param classes [character] (**required**): vector of candidate classes or
#'        types.
#' @param throw.error [logical] (*with default*): whether an error should be
#'        thrown in case of failed validation (`TRUE` by default). If `FALSE`,
#'        the function raises a warning and proceeds.
#' @param length [integer] (*with default*): if not `NULL`, validate that
#'        the length matches the one (or more) provided. This can be used only
#'        when `classes` contains only base vector types, not
#'        [Luminescence::RLum-class] objects or container types.
#' @inheritParams .validate_args
#'
#' @return
#' If `throw.error = TRUE`, the function throws an error and doesn't return
#' anything. Otherwise, it will return a boolean to indicate whether validation
#' was successful or not.
#'
#' @noRd
.validate_class <- function(arg, classes, null.ok = FALSE, throw.error = TRUE,
                            length = NULL, name = NULL, extra = NULL) {

  if (!missing(arg) && is.null(arg) && null.ok)
    return(TRUE)

  if (missing(arg) || sum(inherits(arg, classes)) == 0L ||
      !is.null(length) && !length(arg) %in% length) {
    ## additional text to append after the valid classes to account for
    ## extra options that cannot be validated but we want to report
    classes.extra <- c(sQuote(classes, q = FALSE), extra)
    if (null.ok)
      classes.extra <- c(classes.extra, "NULL")

    msg <- paste0(name %||% .first_argument(), " should be of class ",
                  .collapse(classes.extra, quote = FALSE, last_sep = " or "))
    if (!is.null(length))
      msg <- paste0(msg, " and have length ",
                    .collapse(length, quote = FALSE, last_sep = " or "))
    .error_or_warning(msg, throw.error)
    return(FALSE)
  }
  TRUE
}

#' @title Validate that a variable is not empty
#'
#' @param what [character] (**required**): the type of the variable, used
#'        only in the message reported; if not specified it's inferred from
#'        the type of the variable tested.
#' @param throw.error [logical] (*with default*): whether an error should be
#'        thrown in case of failed validation (`TRUE` by default). If `FALSE`,
#'        the function raises a warning and proceeds.
#' @inheritParams .validate_args
#'
#' @return
#' If `throw.error = TRUE`, the function throws an error and doesn't return
#' anything. Otherwise, it will return a boolean to indicate whether validation
#' was successful or not.
#'
#' @noRd
.validate_not_empty <- function(arg, what = NULL, throw.error = TRUE,
                                name = NULL) {

  ## type of the argument to report if not specified
  if (is.null(what))
    what <- class(arg)[1]

  if (NROW(arg) == 0 || NCOL(arg) == 0) {
    msg <- paste0(name %||% .first_argument(), " cannot be an empty ", what)
    .error_or_warning(msg, throw.error)
    return(FALSE)
  }
  TRUE
}

#' @title Validate that all columns are numerical
#'
#' @description
#' Checks that all columns of a data frame (or matrix) are numerical. A column
#' (other than the first) containing only missing values is accepted.
#'
#' @param x [data.frame] or [matrix] (**required**): the object whose columns
#'        should be validated.
#' @inheritParams .validate_class
#'
#' @return
#' If `throw.error = TRUE`, the function throws an error and doesn't return
#' anything. Otherwise, it will return a boolean to indicate whether validation
#' was successful or not.
#'
#' @noRd
.validate_numeric_columns <- function(x, throw.error = TRUE, name = NULL) {
  is_numeric <- vapply(seq_len(ncol(x)), function(i) {
    col <- x[, i]
    is.numeric(col) || (i > 1 && is.logical(col) && all(is.na(col)))
  }, logical(1))

  if (!all(is_numeric)) {
    msg <- paste0(name %||% .first_argument(),
                  " should only contain numerical values")
    .error_or_warning(msg, throw.error)
    return(FALSE)
  }
  TRUE
}

#' @title Validate the length of a variable
#'
#' @param exp.length [integer] (**required**): the expected length.
#' @param throw.error [logical] (*with default*): whether an error should be
#'        thrown in case of failed validation (`TRUE` by default). If `FALSE`,
#'        the function raises a warning and proceeds.
#' @inheritParams .validate_args
#'
#' @return
#' If `throw.error = TRUE`, the function throws an error and doesn't return
#' anything. Otherwise, it will return a boolean to indicate whether validation
#' was successful or not.
#'
#' @noRd
.validate_length <- function(arg, exp.length, throw.error = TRUE,
                            name = NULL) {
  if (length(arg) != exp.length) {
    msg <- paste0(name %||% .first_argument(), " should have length ", exp.length)
    .error_or_warning(msg, throw.error)
    return(FALSE)
  }
  TRUE
}

#' @title Validate scalar variables
#'
#' @description
#' This function is meant to validate unbounded (integer) scalar variables.
#' The `pos` and `log` arguments are not intended for direct use, they serve
#' to facilitate the implementation of `.validate_positive_scalar()` and
#' `.validate_logical_scalar()`.
#'
#' @param val [numeric] (**required**): value to validate.
#' @param int [logical] (*with default*): whether the value has to be an
#'        integer (`FALSE` by default).
#' @param pos [logical] (*with default*): whether the value has to be positive
#'        (`FALSE` by default).
#' @param nng [logical] (*with default*): whether the value has to be non-negative
#'        (`FALSE` by default).
#' @param log [logical] (*with default*): whether the value has to be logical
#'        (`FALSE` by default).
#' @param inf [logical] (*with default*): whether infinite values are allowed
#'        (`FALSE` by default).
#' @inheritParams .validate_args
#'
#' @return
#' The validated value, unless the validation failed with an error thrown.
#'
#' @noRd
.validate_scalar <- function(val, int = FALSE, pos = FALSE, nng = FALSE, log = FALSE,
                             inf = FALSE, null.ok = FALSE, name = NULL, extra = NULL) {
  if (!missing(val) && is.null(val) && null.ok)
    return(NULL)
  if (missing(val) || NROW(val) != 1 || NCOL(val) != 1 || !is.null(dim(val)) || is.na(val) ||
      (!log && !is.numeric(val)) || (log && !is.logical(val)) ||
      (!inf && val >= .Machine$double.xmax) ||
      (int && val %% 1 != 0) ||
      (pos && val <= 0) || (nng && val < 0)) {
    ## additional text to append for extra options that cannot be validated
    ## but we want to report
    if (null.ok)
      extra <- c(extra, "NULL")
    if (!is.null(extra))
      extra <- paste(" or", .collapse(extra, quote = FALSE, last_sep = " or "))
    .throw_error(name %||% .first_argument(), " should be a single ",
                 if (pos) "positive ", if (nng) "non-negative ",
                 if (int) "integer ", if (log) "logical ",
                 "value", extra)
  }
  val
}

#' @title Validate scalar variables expected to be positive
#'
#' @inheritParams .validate_scalar
#'
#' @noRd
.validate_positive_scalar <- function(val, int = FALSE, inf = FALSE, null.ok = FALSE,
                                      name = NULL, extra = NULL) {
  .validate_scalar(val, int = int, pos = TRUE, inf = inf, null.ok = null.ok,
                   name = name %||% .first_argument(), extra = extra)
}

#' @title Validate scalar variables expected to be non-negative
#'
#' @inheritParams .validate_scalar
#'
#' @noRd
.validate_nonnegative_scalar <- function(val, int = FALSE, inf = FALSE, null.ok = FALSE,
                                         name = NULL, extra = NULL) {
  .validate_scalar(val, int = int, nng = TRUE, inf = inf, null.ok = null.ok,
                   name = name %||% .first_argument(), extra = extra)
}

#' @title Validate logical scalar variables
#'
#' @inheritParams .validate_scalar
#'
#' @noRd
.validate_logical_scalar <- function(val, null.ok = FALSE,
                                     name = NULL, extra = NULL) {
  .validate_scalar(val, log = TRUE, null.ok = null.ok,
                   name = name %||% .first_argument(), extra = extra)
}

#' @title Validate a plot position (keyword or coordinates)
#'
#' @param pos [character] or [numeric] (**required**):
#' The position to validate, either a keyword or a vector of length two.
#'
#' @param sub [logical] (*with default*):
#' Whether the keyword `"sub"` is a valid choice (`FALSE` by default).
#'
#' @return
#' The validated position.
#'
#' @inheritParams .validate_args
#'
#' @noRd
.validate_position <- function(pos, sub = FALSE, name = NULL) {
  valid.pos <- c("left", "center", "right", "topleft", "top", "topright",
                 "bottomleft", "bottom", "bottomright")
  name <- name %||% .first_argument()
  if (is.numeric(pos)) {
    .validate_length(pos, 2, name = name)
    if (anyNA(pos))
      .throw_error(name, " cannot contain missing values")
  } else {
    pos <- .validate_args(pos, c(if (sub) "sub", valid.pos), name = name)
  }
  pos
}

#' @title Validate a filename
#'
#' @param file [character], [list] (**required**):
#' Name of file to validate (can be more than one), or path to a directory to
#' scan for files, or list of file names.
#'
#' @param ext [character] (*optional*):
#' Vector of accepted extensions. If `NULL` (default), no check against the
#' file extension is performed. The check is always case-insensitive.
#'
#' @param pattern [character] (*optional*):
#' A regular expression pattern to select files from a directory. If `NULL`
#' (default), no pattern is applied, which corresponds to selecting all files
#' found. It is considered only when `file` is a path to a directory.
#'
#' @param scan.dir [logical] (*with default*):
#' Whether directories should be scanned for files (`TRUE` by default).
#'
#' @param recursive [logical] (*with default*):
#' Whether the scan of a path for files should be done recursively (`FALSE`
#' by default).
#'
#' @inheritParams .validate_class
#'
#' @return
#' A list of file names or a single file name or `NULL`, unless the validation
#' failed with an error thrown.
#'
#' @noRd
.validate_file <- function(file, ext = NULL, pattern = NULL,
                           scan.dir = TRUE, recursive = FALSE,
                           throw.error = TRUE, verbose = TRUE) {
  .validate_class(file, c("character", "list"))
  .validate_not_empty(file)
  .validate_class(pattern %||% "", "character", length = 1)

  ## if it's a list, we only validate its elements and return it as is
  if (inherits(file, "list")) {
    lapply(file, .validate_class, classes = "character", length = 1,
           name = "All elements of 'file'")
    return(file)
  }

  ## if it's a character vector, we return it as a list
  if (length(file) > 1) {
    return(as.list(file))
  }

  ## check if it's a path: if we find multiple files (or none), we return
  if (scan.dir) {
    files_in_path <- .scan_path_for_files(file, pattern, recursive, verbose)
    if (length(files_in_path) != 1) {
      return(as.list(files_in_path))
    }

    ## this was not a path or the path contained a single file
    file <- files_in_path
  }

  ## check if it's a URL, in which case download the file locally
  ## .download_file() returns one of these:
  ## - NULL: the URL is not valid, so we continue with `file`
  ## - NA:   the download failed, so we exit
  ## - else: the download was successful, so we continue with `url_file`
  url_file <- tempfile("url_file_", fileext = paste0(".", ext[1]))
  url_file <- .download_file(file, destfile = url_file, verbose = verbose)
  if (identical(url_file, NA)) {
    return(NULL)
  }
  if (!is.null(url_file)) {
    file <- url_file
  }

  ## from now on, we are dealing with a filename
  filename <- normalizePath(file, mustWork = FALSE)
  info <- file.info(filename)
  if (is.na(info$size) || isTRUE(info$isdir)) {
    .error_or_message(paste0("File '", filename, "' does not exist"),
                      throw.error)
    return(NULL)
  }

  if (!is.null(ext)) {
    file.ext <- tools::file_ext(filename)
    if (!tolower(file.ext) %in% tolower(ext)) {
      msg <- paste0 ("File extension '", file.ext, "' is not supported, only ",
                     .collapse(ext, last_sep = " and "),
                     ifelse(length(ext) > 1, " are", " is"), " valid")
      .error_or_message(msg, throw.error)
      return(NULL)
    }
  }

  if (info$size == 0) {
    .error_or_message(paste0("File '", filename, "' is a zero-byte file"),
                      throw.error)
    return(NULL)
  }

  filename
}

#' Find the files matching a given pattern in a path
#'
#' @param path [character] (**required**):
#' The path to search.
#'
#' @inheritParams .validate_file
#'
#' @return
#' A vector of file names, or `NULL` if no files are found.
#'
#' @noRd
.scan_path_for_files <- function(path, pattern, recursive, verbose) {
  ## return immediately if this is not a path to a directory
  if (!dir.exists(path) || length(dir(path)) == 0) {
    return(path)
  }

  if (verbose) {
    .throw_message("Directory detected, looking for files",
                   if (!is.null(pattern))
                     paste(" matching the", .collapse(pattern), "pattern"),
                   " ...", error = FALSE)
  }

  tryCatch(files <- dir(path, pattern = pattern, recursive = recursive,
                        full.names = TRUE, include.dirs = FALSE),
           error = function(e) .throw_error(e$message))
  if (length(files) == 0 && verbose) {
    .throw_message("No files matching the given pattern found in directory")
    files <- NULL
  }

  files
}

#' @title Validate the originator of an RLum object
#'
#' @param object [Luminescence::RLum-class] (**required**):
#' object whose originator should be checked.
#' @inheritParams .validate_args
#'
#' @return
#' The validated value, unless the validation failed with an error thrown.
#'
#' @noRd
.validate_originator <- function(object, choices, name = NULL) {
  if (.check_originator(object, choices))
    return(object@originator)
  .throw_error(paste0(name %||% .first_argument(), " has an unsupported originator ",
                      "(expected ", .collapse(choices), ", but found '",
                      object@originator, "')"))
}

#' @title Check that the originator matches a set of choices
#'
#' @inheritParams .validate_originator
#'
#' @return
#' A logical value.
#'
#' @noRd
.check_originator <- function(object, choices) {
  .hasSlot(object, "originator") && object@originator %in% choices
}

#' @title Validate and compute the number of cores to use
#'
#' @param cores [integer], [numeric] (**required**):
#' Number of cores or `NULL`.
#'
#' @return
#' An integer value corresponding to the minimum between the requested and the
#' available cores, or the number of available cores - 2 if `cores = NULL`.
#'
#' @noRd
.validate_cores <- function(cores) {
  .validate_positive_scalar(cores, int = TRUE, null.ok = TRUE, name = "'cores'")
  available.cores <- parallel::detectCores()

  if (is.null(cores))
    return(max(available.cores - 2, 1))

  ## numeric input
  if (cores > available.cores) {
    .throw_warning("Number of cores limited to the maximum ",
                   "available (", available.cores, ")")
  }
  min(cores, available.cores)
}

#' Validate a vector used for signal and background integrals
#'
#' @param integral [vector] [integer] (**required**):
#' the vector to validate.
#'
#' @param int [logical] (*with default*):
#' whether the integral values should be integers (`TRUE` by default).
#'
#' @param min [integer] (*with default*):
#' the minimum value for the integral. By default the minimum value is 1 if
#' `int = TRUE` (channels), and 0 otherwise (measurements).
#'
#' @param max [integer] (*with default*):
#' the maximum value for the integral.
#'
#' @param list.ok [logical] (*with default*):
#' whether the argument should be considered valid also as a list (`FALSE` by
#' default).
#'
#' @param na.ok [logical] (*with default*):
#' whether the argument should be considered valid also when it's exactly `NA`
#' (`FALSE` by default).
#'
#' @inheritParams .validate_args
#'
#' @return
#' A vector with negative elements and `NA` values removed, sorted and without
#' duplicates, unless the validation failed with an error thrown. If `max`
#' is not `NULL`, then the integral is capped to the value specified.
#'
#' @noRd
.validate_integral <- function(integral, int = TRUE, min = ifelse(int, 1, 0), max = Inf,
                               null.ok = FALSE, list.ok = FALSE, na.ok = FALSE,
                               name = NULL) {
  if (null.ok && is.null(integral) || na.ok && identical(integral, NA))
    return(integral)
  name <- name %||% .first_argument()
  .validate_class(integral, c("integer", "numeric", if (list.ok) "list"),
                  null.ok = null.ok, extra = if (na.ok) "NA" else NULL, name = name)
  if (list.ok && inherits(integral, "list")) {
    return(lapply(integral, .validate_integral,
                  name = paste("All elements of", name)))
  }
  if (min > max)
    .throw_error(name, " is expected to be at least ", min,
                 ", but the maximum allowed is ", max)
  if (is.infinite(min(integral)))
    .throw_error(name, " contains only infinite values")
  orig.length <- length(integral)
  integral <- integral[!is.na(integral) & between(integral, min, max)]
  if (length(integral) == 0)
    .throw_error(name, " contains no elements between ", min, " and ", max)
  else if (length(integral) != orig.length)
    .throw_warning(name, " contains out of bounds elements, reset to be between ",
                   min(integral), " and ", max(integral))
  if (int && any(integral != as.integer(integral), na.rm = TRUE))
    .throw_error(name, " should be a vector of integers")
  if (length(integral) == 2 && diff(integral) > 1 && int)
    .throw_warning(name, " was defined as c(", .format_range(integral, sep = ", "),
                   ") but in general we would expect it to be defined as ",
                   .format_range(integral), ", please check your input")
  sort(unique(integral))
}

#' Convert integral from time/temperature to channel numbers
#'
#' @param x.range [numeric] (**required**)
#' The measurement values.
#'
#' @param integral [numeric] (**required**):
#' The integral range expressed as time/temperature.
#'
#' @param unit [character] (**required**):
#' The measurement unit expected ("time" or "temperature").
#'
#' @inheritParams .validate_integral
#'
#' @return
#' The best matching channel numbers corresponding to the given measurement
#' range, unless the validation failed with an error thrown. If all integral
#' values are outside the object range, a warning is thrown and the lower or
#' upper bound (whichever is closest) of the valid values is returned.
#'
#' @noRd
.convert_to_channels <- function(x.range, integral, unit,
                                 null.ok = FALSE, na.ok = FALSE,
                                 list.ok = FALSE, name = NULL) {
  if (null.ok && is.null(integral) || na.ok && identical(integral, NA))
    return(integral)

  name <- name %||% .first_argument(idx = 2)
  .validate_class(integral, c("integer", "numeric", if (list.ok) "list"),
                  null.ok = null.ok, extra = if (na.ok) "NA" else NULL,
                  name = name)
  if (list.ok && inherits(integral, "list")) {
    return(lapply(integral, .convert_to_channels, x.range = x.range, unit = unit,
                  null.ok = null.ok, na.ok = na.ok, list.ok = FALSE,
                  name = paste("All elements of", name)))
  }

  integral <- integral[!is.na(integral)]
  if (length(integral) == 0)
    .throw_error(name, " contains no elements in ", .format_range(x.range))
  if (min(integral) > max(x.range) || max(integral) < min(x.range))
    .throw_warning("Conversion of ", name, " from ", unit,
                   " to channels failed: expected values in ",
                   .format_range(x.range))

  integral.min <- which.min(abs(min(integral) - x.range))
  integral.max <- which.min(abs(max(integral) - x.range))
  integral.min:integral.max
}

#' Check that a suggested package is installed
#'
#' Report a message with installation instructions if a suggested package
#' is not available.
#'
#' @param pkg [character] (**required**): name of the package to check.
#' @param reason [character] (*with default*): subject of the sentence,
#'        helpful to clarify why the package is being required.
#' @param throw.error [logical] (*with default*): whether an error should be
#'        thrown in case of failed validation (`TRUE` by default). If `FALSE`,
#'        the function raises a warning and proceeds.
#'
#' @return
#' If `throw.error = TRUE`, the function throws an error and doesn't return
#' anything. Otherwise, it will return a boolean to indicate whether validation
#' was successful or not.
#'
#' @noRd
.require_suggested_package <- function(pkg, reason = "This function",
                                       throw.error = TRUE) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    msg <- sprintf(paste("%s requires the '%s' package: to install it,",
                         "run `install.packages('%s')` in your R console"),
                   reason, pkg, pkg)
    .error_or_warning(msg, throw.error)
    return(FALSE)
  }
  TRUE
}

#' Create a list of objects repeated a given number of times
#'
#' @param x [vector] (**required**) An object to be repeated into a list.
#' @param length [integer] (**required**) Length of the list to be produced.
#'
#' @return
#' A list with the object repeated the specified number of times.
#'
#' @noRd
.listify <- function(x, length) {
  if (!inherits(x, "list"))
    x <- list(x)
  rep(x, length = length)
}

#' Comma-separated string concatenation
#'
#' Collapse the elements of a vector into a comma-separated string, with
#' the option of quoting each element.
#'
#' @param x [vector] (**required**): A vector of elements to be collapsed into
#'        a comma-separated string.
#' @param quote [logical] (*with default*): Whether each element should be
#'        surrounded by single quotes (`TRUE` by default).
#' @param last_sep [character] (*with default*): Separator to use before the
#'        last element (`", "` by default). This should contain the desired
#'        spacing around it (e.g. " or ").
#'
#' @return
#' A comma-separated string where each element of the original vector is
#' optionally surrounded by single quotes.
#'
#' @noRd
.collapse <- function(x, quote = TRUE, last_sep = ", ") {
  x <- if (quote) sQuote(x, FALSE) else as.character(x)
  if (length(x) < 2)
    return(toString(x))
  head <- head(x, -2)
  tail <- paste0(tail(x, 2)[1], last_sep, tail(x, 1))
  toString(c(head, tail))
}

#' Compute and format the range of a vector
#'
#' @param vals [numeric] (**required**): A numeric vector.
#' @param sep [character] (*with default*): Separator character.
#' @param nsmall [integer] (*with default*): Minimum number of digits to the
#'        right of the decimal point.
#'
#' @return
#' A string with the range of the vector formatted as `min:max`.
#'
#' @noRd
.format_range <- function(vals, sep = ":", nsmall = 0L) {
  rng <- tryCatch(range(vals, na.rm = TRUE),
                  warning = function(w) c(NA, NA))
  paste(format(rng, nsmall = nsmall, trim = TRUE), collapse = sep)
}

#' Print a labelled result line to the terminal
#'
#' Print a single line of the form "\nlabel  val" or "\nlabel  val ± err",
#' where the label is padded to a fixed width.
#'
#' @param label [character] (**required**):
#' label to report.
#'
#' @param val [numeric], [character] (**required**):
#' value to report. If `err` is `NULL`, `val` is printed as is, which allows
#' pre-formatted quantities or strings to be passed.
#'
#' @param err [numeric] (*optional*):
#' error to report. If provided, the line reads "val ± err", with both rounded
#' to `digits` decimals.
#'
#' @param digits [integer] (*with default*):
#' number of decimal places used to round `val` and `err` (2 by default).
#' Ignored if `err` is `NULL`.
#'
#' @return
#' The formatted string is printed to the terminal.
#'
#' @noRd
.cat_result <- function(label, val, err = NULL, digits = 2L) {
  if (!is.null(err))
    val <- paste(round(val, digits), "\u00b1", round(err, digits))
  cat(sprintf("\n %-26s", label), val)
}

#' Compress consecutive values of an integer vector into ranges
#'
#' @param vals [integer] (**required**): An integer vector.
#'
#' @return
#' A character vector, where each element is a range over consecutive values.
#'
#' @noRd
.compress_ranges <- function(vals) {
  runs <- split(vals, cumsum(c(1, diff(vals) != 1)))
  unname(vapply(runs, function(r) {
    if (length(r) == 1) as.character(r)
    else .format_range(r)
  }, character(1)))
}

#' Report message about file import
#'
#' @param file [character] (**required): A file name.
#' @param verbose [logical] (**required**): Enable/disable output to the terminal.
#' @param extra [list] (*optional*): Further messages to report.
#'
#' @return
#' A message is produced on the terminal. This assumes that
#' `.set_function_name()` has been called before entering this function.
#'
#' @noRd
.output_import_message <- function(file, verbose, extra = NULL) {
  if (!verbose) return()
  top.idx <- length(.LuminescenceEnv$fn_stack)
  cat(sprintf("\n[%s()] Importing ...", .LuminescenceEnv$fn_stack[[top.idx]]))
  cat("\n path: ", dirname(file))
  cat("\n file: ", .shorten_filename(basename(file)))
  for (k in names(extra))
    cat(sprintf("\n %s: %s", k, extra[[k]]))
  cat("\n")
}

#' Shorten a filename
#'
#' Shorten a filename to the given width by cutting out characters from the
#' middle, leaving the most significant parts.
#'
#' @param filename [character] (**required**) A file name; can be a vector
#' @param max.width [integer] (*with default*) The maximum width available
#'
#' @return
#' A filename not longer than the maximum available width.
#'
#' @noRd
.shorten_filename <- function(filename, max.width = 70) {
  ## optimised for speed with ChatGPT, 2025
  ## get length
  name.len <- nchar(filename, keepNA = FALSE)

  ## logical index of names to shorten
  to_shorten <- name.len > max.width

  ## get out if nothing needs shortening
  if (!any(to_shorten))
    return(filename)

  # calculate parts
  dots <- "..."  # \u2026
  max.width <- max.width - nchar(dots)
  part1_last <- floor(max.width / 2)
  part2_first <- floor(name.len[to_shorten] - max.width / 2) + 1

  # shorten what needs to be shortened
  filename[to_shorten] <- paste0(
    substring(filename[to_shorten], 1, part1_last),
    dots,
    substring(filename[to_shorten], part2_first)
  )

  ## return
  filename
}

#'@title Affine Transformation of Values
#'
#' @description
#' Affine (linear) transformation of values.
#'
#'@param x [numeric] (*required*): values to be transformed
#'
#'@param range_old [numeric] (*required*): original scale limits
#'
#'@param range_new [numeric] (*required*): new scale limits
#'
#' @return
#' Rescaled values.
#'
#'@examples
#' x <- stats::rnorm(100)
#' y_dens <- stats::stats::density(x)
#' .rescale(
#'  x = y_dens$y,
#'  range_old = c(min(y_dens$y), max(y_dens$y)),
#'  range_new = c(0,20))
#'
#'@noRd
.rescale <- function(x, range_old, range_new) {
  range_new[1] +
    (x - range_old[1]) * (range_new[2] - range_new[1]) /
    (range_old[2] - range_old[1])
}

# Terminal output control -------------------------------------------------
#'@title Consistent Terminal Output Field Formatting 
#'
#'@description A tabulated like output with fixed distances
#'
#'@param label [character]: the label to show
#'
#'@param value [numeric] [character]: the value of the label
#'
#'@param lnb [character]: a line break character
#'
#'@return terminal output
#'
#'@examples 
#'
#'.tout_field("test", 2)
#'
#'@noRd
.tout_field <- function(label, value, lnb = "") {
   paste0(lnb[1L],"  ", sprintf("%-16s", paste0(label, ": ")), value)
}

#' @title Draw a Sparline on the Terminal
#' 
#' @description
#' Renders the terminal output a little bit more fancy by drawing 
#' a sparkline with UTF-8 characters
#' 
#' @param y [numeric] (**required**): numeric values for which we desire the 
#' spark line
#' 
#' @param width [integer] (*with default*): specifies the output width 
#' in the terminal
#' 
#' @return terminal output; a sparkline
#' 
#' @examples
#' .tout_sparkline(dnorm(seq(-3,3,0.1)))
#'
#'@noRd
.tout_sparkline <- function(y, width = 40L, barcode = FALSE) {
  ## Assisted-by: Mistral Large 4-1t-a52b, 2026-12-22
  ##              ChatGPT, 6.2 for additional optimisation
  
  ## we always remove NA values
  y <- y[!is.na(y)]
  
  ## get length of y
  n <- length(y)
  
  ## return nothing if nothing is to be shown
  if (!length(y)) 
    return("")
  
  if (n > width) {
    bins <- ((seq_len(n) - 1) * width) %/% n + 1L
    y <- drop(rowsum(y, bins, reorder = FALSE)) / tabulate(bins)
  }
  
  ## calculate range and span
  rng <- range(y)
  span <- rng[2L] - rng[1L]
  
  ## return a single value of 
  if (span == 0) 
    return(strrep("\u2581", length(y)))
  
  if(barcode) {
    lvl <- pmin.int(
      8L, 
      pmax.int(1L,
               ceiling((y - rng[1L]) / span * 8)))
    
    lvl[is.na(lvl)] <- 1L
    intToUtf8(0x2590L - lvl)
  } else {
    
    ## calculate height and print
    lvl <- pmax.int(
      1L, 
      ceiling((y - rng[1L]) / span * 8))
    intToUtf8(0x2580L + lvl)
    
  }
  
}
