## Assisted-by: Mistral Large 4-1t-a52b, 2026-12-23
#' Class `"RLum.list"`
#'
#' A list that can only hold objects of class [Luminescence::RLum-class].
#'
#' @description
#' `RLum.list` is an add-on to the [Luminescence::RLum-class] family: it extends
#' a plain [list] (so all standard list methods such as `length()`, `[[`, `[`,
#' `lapply()` work on it) as well as methods for [Luminescence::RLum-class] objects. 
#' The object carries the usual metadata slots (`.uid`, `.pid`, `originator`,
#' `info`), while the list elements themselves are stored in the list data
#' part (`.Data`). 
#' 
#' A validity function guarantees that the list contains only
#' [Luminescence::RLum-class] objects: `NULL` elements and objects of any other
#' class are rejected, both at construction time and when elements are replaced
#' via `[[<-` or `[<-`.
#'
#' This is useful for functions that require a lists of 
#' [Luminescence::RLum-class] objects only.
#'
#' @name RLum.list-class
#'
#' @docType class
#'
#' @seealso [Luminescence::methods_RLum] for the accessor methods (`[`, `[[`, `$`,
#' `[<-`, `[[<-`) defined for `RLum.list`.
#'
#' @slot .Data
#' The list data part, of class [list], containing the
#' [Luminescence::RLum-class] objects. Standard list
#' methods (`length()`, `[[`, `[`, `lapply()`, ...) work on the object.
#'
#' @slot .pid
#' Object of class [character] for a parent id. This allows nesting `RLum-class` objects
#' at will. The parent id can be the uid of another object.
#'
#' @slot .uid
#' Object of class [character] for a unique object identifier. This id is
#' usually calculated using the internal function `create_UID` if the function [Luminescence::set_RLum]
#' is called.
#'
#' @slot info
#' Object of class [list] for additional information on the object itself.
#'
#' @slot originator
#' Object of class [character] containing the name of the producing
#' function for the object. Set automatically by using the function [Luminescence::set_RLum].
#'
#' @section Objects from the Class:
#' Objects can be created by calls of the form `set_RLum("RLum.list", ...)` or
#' `as(list_of_RLum_objects, "RLum.list")`.
#'
#' @section Class version: 0.1.0
#'
#' @author
#' Sebastian Kreutzer, F2.1 Geophysical Parametrisation/Regionalisation, 
#' LIAG Institute for Applied Geophysics (Germany), 
#' Mistral Large 4-1t-a52b, 2026-12-23
#'
#' @seealso [Luminescence::RLum-class], [Luminescence::RLum.Analysis-class],
#' [Luminescence::RLum.Results-class], [Luminescence::set_RLum], [Luminescence::get_RLum]
#'
#' @keywords classes
#'
#' @examples
#' showClass("RLum.list")
#'
#' ## create an empty object
#' set_RLum(class = "RLum.list")
#'
#' ## create an object from a list of RLum objects
#' obj <- set_RLum(
#'   class = "RLum.list",
#'   .Data = list(
#'     set_RLum(class = "RLum.Analysis"),
#'     set_RLum(class = "RLum.Results")
#'   )
#' )
#' obj
#'
#' ## standard list methods work
#' length(obj)
#' obj[[1]]
#'
#' ## only RLum objects are allowed
#' \dontrun{
#' set_RLum(class = "RLum.list", .Data = list(1, 2))
#' }
#'
#' @export
setClass("RLum.list",
         contains = c("list", "RLum")
)

## validity ------------------------------------------------------------------
## The list data part (.Data) must contain only RLum-class objects:
## no NULL, no objects of any other class.
setValidity("RLum.list", function(object) {
  .set_function_name("set_RLum")
  ## note RLumSK: we cannot use unset here, as it messes with the 
  ## stack, however, all other functions appear to function normally 
  ## with the appropriate terminal output.

  x <- object@.Data
  if (length(x) > 0L) {
    bad <- which(vapply(x, \(el) is.null(el) || !inherits(el, "RLum"), logical(1)))
    if (length(bad) > 0L)
      .throw_error(paste0("element(s) ", .collapse(bad),
                    " of the list are not of class 'RLum' ",
                    "(NULL and other objects are not allowed in an 'RLum.list')"))
  }
  TRUE
})


## as() ----------------------------------------------------------------------
## COERCE list >> RLum.list AND RLum.list >> list
#' as() - RLum-object coercion
#'
#' for `[RLum.list-class]`
#'
#' **[Luminescence::RLum.list-class]**
#'
#' \tabular{ll}{
#'  **from** \tab **to**\cr
#'   `list` \tab `list`\cr
#' }
#'
#' Coercing a [list] to `RLum.list` validates that all elements are
#' [Luminescence::RLum-class] objects; coercing an `RLum.list` to [list] drops
#' all class features and returns a plain list (equivalent to
#' `get_RLum(..., drop = TRUE)`).
#'
#' @param from [list] or [Luminescence::RLum.list-class] (**required**):
#' object to be coerced from.
#'
#' @param to [character] (**required**):
#' class name to be coerced to.
#'
#' @param strict Unused.
#'
#' @name as
#' @aliases coerce,list,RLum.list-method coerce,RLum.list,list-method
setAs("list", "RLum.list",
      function(from, to) {
        set_RLum(class = "RLum.list", .Data = from, originator = "coercion")
      })

setAs("RLum.list", "list",
      function(from) {
        get_RLum(from, drop = TRUE)
      })


## show() --------------------------------------------------------------------
#' @describeIn show
#' Show the structure of `RLum.list` objects.
#'
#' @export
setMethod("show",
          signature(object = "RLum.list"),
          function(object) {

            width <- getOption("width")

            objects <- slot(object, ".Data")
            n <- length(objects)

            originator <- object@originator[1L]
            if (is.na(originator) || !nzchar(originator))
              originator <- "(not set)"
            else
              originator <- paste0(originator, "()")

            ## header line with rule, as in the other RLum show() methods
            prefix <- paste0(strrep(.tout_tree[["rule"]], 2L))
            header <- paste0(prefix, " RLum.list-class ")
            rule <- paste0(
              prefix,
              header,
              strrep(.tout_tree[["rule"]],
                     max(1L, width - nchar(header, type = "width")))
            )

            out <- c(
              "",
              rule,
              .tout_field(
                c("originator", "info elements", "total objects"), 
                c(originator, length(object@info), n))
            )

            ## empty object case
            if (n == 0L) {
              cat(c(
                out,
                paste0(
                  "  ", .tout_tree[["last"]], " ",
                  "<empty object, cannot be used for further analysis>"
                )
              ), sep = "\n")
              return(invisible(object))
            }

            ## one block per element class
            classes <- vapply(objects, function(x) class(x)[1L], character(1))
            uclasses <- unique(classes)
            counts <- tabulate(match(classes, uclasses))
            branch <- c(rep(.tout_tree[["branch"]], length(uclasses) - 1L),
                        .tout_tree[["last"]])
            vert <- if (identical(.tout_tree[["branch"]], "\u251C\u2500"))
              "\u2502" else "|"

            ## collapse consecutive indices into ranges: #1-#9, #12
            fmt_idx <- function(idx) {
              br <- c(0L, which(diff(idx) != 1L), length(idx))
              paste(vapply(seq_len(length(br) - 1L), function(k) {
                a <- idx[br[k] + 1L]; b <- idx[br[k + 1L]]
                if (a == b) paste0("#", a) else paste0("#", a, "-#", b)
              }, character(1)), collapse = ", ")
            }

            ## recordType signature of an RLum.Analysis object (NULL for
            ## other classes, which are always shown individually)
            ## The NULL is not really needed, however, we keep that for 
            ## safe-guarding. 
            sig <- function(x) if (inherits(x, "RLum.Analysis"))
              vapply(x@records, function(r) as.character(r@recordType),
                     character(1))

            blocks <- lapply(seq_along(uclasses), function(i) {
              idx <- which(classes == uclasses[i])
              is_ana <- uclasses[i] == "RLum.Analysis"
              cont <- if (identical(branch[i], .tout_tree[["last"]]))
                strrep(" ", 5L) else paste0("  ", vert, "  ")

              ## group RLum.Analysis elements by identical record signature
              keys <- if (is_ana) vapply(objects[idx], function(x)
                paste(sig(x), collapse = "\r"), character(1)) else as.character(idx)
              proto <- idx[!duplicated(keys)]

              unlist(lapply(seq_along(proto), function(p) {
                members <- idx[keys == keys[match(proto[p], idx)]]
                notes <- character(0)
                if (length(members) > 1L)
                  notes <- c(notes, paste0("same record structure ",
                                           .tout_tree[["times"]], " ",
                                           length(members), ", prototype shown"))
                if (is_ana && p > 1L) {
                  ra <- sig(objects[[members[1L]]]); rb <- sig(objects[[proto[1L]]])
                  d <- if (length(ra) != length(rb))
                    paste0("records (", length(ra), " vs ", length(rb),
                           " records)")
                  else paste0("recordType differs at position ",
                              paste(which(ra != rb), collapse = ", "),
                              ": ", paste(ra[ra != rb], " vs ",
                                          rb[ra != rb], collapse = "; "))
                  notes <- c(notes, paste0("differs from #", proto[1L], ": ", d))
                }
                lab <- paste0(fmt_idx(members),
                              if (length(notes))
                                paste0(" (", paste(notes, collapse = ", "), ")"))
                b2 <- if (p == length(proto))
                  .tout_tree[["last"]] else .tout_tree[["branch"]]
                ## capture the nested show() output, dropping its header
                ## (leading blank line + rule line or "[class]" line)
                ## without touching the original show() methods
                co <- capture.output(show(objects[[members[1L]]]))
                if (length(co) && !nzchar(co[1L])) co <- co[-1L]
                if (length(co) && (grepl(.tout_tree[["rule"]], co[1L], fixed = TRUE) ||
                                    grepl("^\\s*\\[RLum\\..*-class\\]\\s*$", co[1L])))
                  co <- co[-1L]
                c(paste0(cont, b2, " ", lab),
                  paste0(cont, "   ", co))
              }), use.names = FALSE)
            })
            blocks <- lapply(seq_along(uclasses), function(i)
              c(paste0("  ", branch[i], " ", uclasses[i], " ",
                       .tout_tree[["times"]], " ", counts[i]), blocks[[i]]))

            cat(c(out, unlist(blocks, use.names = FALSE)), sep = "\n")
            invisible(object)
          }
)


## set_RLum() ----------------------------------------------------------------
#' @describeIn set_RLum
#' Construction method for [Luminescence::RLum.list-class] objects.
#'
#' @param .Data [list] (*optional*):
#' list of [Luminescence::RLum-class] objects, stored in the list data part
#' of the object. `NULL` elements and objects of any other class are removed;
#' if nothing valid remains, an error is thrown. If the list has no names,
#' default names are assigned (the class of each element, made unique via
#' [make.unique()]).
#'
#' @param info [list] (*optional*):
#' a list containing additional info data for the object.
#'
#' @export
setMethod(
  "set_RLum",
  signature = "RLum.list",
  definition = function(
    class,
    originator,
    .uid,
    .pid,
    .Data = list(),
    info = list()) {

    ## set functions names for custom error messages 
    .set_function_name("set_RLum")
    on.exit(.unset_function_name(), add = TRUE)

    ## allow self set to reset an RLum.list object
    if (inherits(.Data, "RLum.list")) {
      info <- c(.Data@info, info)
      if (isTRUE(is.na(.pid)))
        .pid <- .Data@.uid
      .Data <- as(.Data, "list")
    }

    ## ensure that only RLum objects (no NULL, no other classes) are kept
    n_input <- length(.Data)
    .Data <- .rm_nonRLum(.rm_NULL_elements(.Data))
    if (length(.Data) < n_input) {
      .throw_warning("Non-RLum objects have been removed from the list ",
                     "to construct the 'RLum.list' object")
    }
    if (length(.Data) == 0L && n_input > 0L) {
      .throw_error("Cannot construct an 'RLum.list' object: the list contains ",
                   "no objects of class 'RLum'")
    }

    ## assign default names (class of each element, made unique) unless the
    ## input list already carries names, so that names() is never NULL
    
    ## list name handling: 
    ## - If names exist keep the names and add the RLum-class type in parentheses
    ## - If no names exist assign default names
    if (length(.Data) > 0L) {
      class_names <- vapply(.Data, function(x) class(x)[1L], character(1))
    
    if (is.null(names(.Data))) 
      names(.Data) <- paste0("#", seq_along(.Data), " (",class_names, ")")
    else 
      names(.Data) <- paste0(names(.Data), " (",class_names, ")")
    
    }

    ## produce the object; the validity check rejects anything invalid
    newRLumList <- new(
      "RLum.list",
      .Data = .Data,
      originator = originator,
      info = info,
      .uid = .uid,
     .pid = .pid)

    return(newRLumList)
  }
)


## get_RLum() ----------------------------------------------------------------
#' @describeIn get_RLum
#' Accessor method for [Luminescence::RLum.list-class] objects.
#'
#' With `drop = TRUE` (the default) all specific class features are dropped and
#' a named [list] of the contained [Luminescence::RLum-class] objects is
#' returned. With `drop = FALSE` an object of class `RLum.list` is returned,
#' which allows filtering using the `class` argument (a regular expression
#' matched against the class of each element).
#'
#' Returns:
#'
#' 1. [list] of [Luminescence::RLum-class] objects for `drop = TRUE` or
#' 2. an [Luminescence::RLum.list-class] object for `drop = FALSE`.
#'
#' @param class For `RLum.list` objects: [character] (*optional*):
#' regular expression matched against the class of each element, e.g.
#' `class = "^RLum\\.Analysis$"` or `class = "RLum\\.Data"`. If `NULL`
#' (default), all elements are returned. (For `list` objects, see above.)
#'
#' @param drop For `RLum.list` objects: [logical] (*with default*):
#' if `TRUE` (default), drop all class features and return a plain [list];
#' if `FALSE`, return an [Luminescence::RLum.list-class] object.
#'
#' @export
setMethod(
  "get_RLum",
  signature = "RLum.list",
  definition = function(object, class = NULL, drop = TRUE) {
    .set_function_name("get_RLum")
    on.exit(.unset_function_name(), add = TRUE)

    ## input parameter validation
    .validate_class(class, "character", null.ok = TRUE)
    .validate_logical_scalar(drop)

    ## the elements live in the list data part; their names are stored in
    ## the "names" attribute of the object itself
    .Data <- slot(object, ".Data")
    names(.Data) <- attr(object, "names")

    ## filter by class using regular expressions
    if (!is.null(class)) {
      sel <- vapply(.Data, function(x) {
        any(vapply(class, function(cl) grepl(cl, class(x)[1L]), logical(1)))
      }, logical(1))
      .Data <- .Data[sel]
    }

    if (drop) {
      ## drop all class features and return a simple list
      return(as(.Data, "list"))
    }

    ## keep the class features
    set_RLum(
      class = "RLum.list",
      originator = object@originator,
      .Data = .Data,
      info = object@info,
      .pid = object@.pid
    )
  }
)
