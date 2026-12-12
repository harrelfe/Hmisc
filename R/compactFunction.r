# Claude Opus 5.5 High 2026-12-12          68 lines
#' Make a User Function Self-Contained and Compact for Storage
#'
#' Prepares a user-supplied function for storage inside a fit object or other list that will be saved with [saveRDS()] or [save()].  When R serializes a function it also serializes the function's enclosing environment and, when the function was defined with `options(keep.source=TRUE)` (the default in RStudio, Positron, and `knitr`), the source reference to the whole file in which the function was defined.  A function created inside another function therefore carries every object in that function's frame (e.g., a large dataset), and a function defined in a long script or report carries the text of the entire file.  `compactFunction` removes both: it resets the function's environment to [globalenv()], which is serialized as a reference and not by its contents, and it removes source references using [utils::removeSource()].  The result typically serializes to a few hundred bytes.
#'
#' Because the environment is replaced, the function must be self-contained: every name it uses must be one of its own arguments, a variable it creates itself, or an object in a package on the search path (including base R).  Auxiliary information such as a mean of `y` must be given as an argument default, e.g. `yt <- function(y, bar) y - bar; formals(yt)$bar <- mean(y)`, so that it is stored as a literal value in the function definition.  `compactFunction` uses [codetools::findGlobals()] to find every free name in the function and stops with an error naming any that are found only in the global environment, only in an enclosing function's frame, or nowhere at all.  Without this check such a function would run in the current session but fail in a new session after the object containing it is loaded.  Objects from packages that are not attached by default should be referenced as `pkg::name` (e.g. `splines::ns`) so that the function works when the package is not attached.
#'
#' An argument default that is itself a function (e.g., `formals(yt)$g <- myhelper`) is made compact and checked the same way, so a helper function may be supplied that way.  Primitive functions (e.g., `sqrt`) and functions defined in a package namespace (e.g., `qlogis`) are returned unchanged.  A package function's environment is its package namespace, which is serialized as a reference (the package name) rather than by its contents, so it carries no extraneous objects; its code is serialized in full.  Its environment must not be changed, because package functions often call objects that are internal to the package and are found only through the namespace.
#'
#' @param f a function
#' @param name character string used to identify `f` in error messages.  Defaults to the expression passed as `f`.
#'
#' @returns `f` with its environment set to [globalenv()] and source references removed
#' @md
#' @seealso [utils::removeSource()], [codetools::findGlobals()]
#' @author Frank Harrell
#' @export
#'
#' @examples
#' y  <- c(3, 7, 7, 12, 20, 31)
#' mk <- function() {
#'   big <- rnorm(1e6)       # an object that should not be stored with yt
#'   yt  <- function(y, bar) y - bar
#'   formals(yt)$bar <- mean(y)
#'   yt
#' }
#' yt <- mk()
#' length(serialize(yt, NULL))
#' yt <- compactFunction(yt)
#' length(serialize(yt, NULL))
#' yt
#' # A function that is not self-contained gives an error
#' m <- mean(y)
#' g <- function(y) y - m
#' try(compactFunction(g))
compactFunction <- function(f, name = deparse(substitute(f))) {
  name <- paste(name, collapse = ' ')
  if(! is.function(f)) stop(name, ' must be a function')
  env <- environment(f)
  if(is.primitive(f) || isNamespace(env) || identical(env, baseenv())) return(f)

  ## Argument defaults that are functions are compacted and checked too
  fm <- formals(f)
  for(a in names(fm)) if(is.function(fm[[a]]))
    fm[[a]] <- compactFunction(fm[[a]], name=paste0(name, '$', a))
  formals(f) <- fm

  environment(f) <- globalenv()
  f <- utils::removeSource(f)

  ## Free names must be found in a package on the search path (which
  ## includes base), not in the global environment
  g    <- codetools::findGlobals(f, merge=FALSE)
  nams <- unique(c(g$functions, g$variables))
  ok   <- vapply(nams, function(v)
                   exists(v, envir=parent.env(globalenv()), inherits=TRUE),
                 TRUE)
  bad  <- nams[! ok]
  if(length(bad))
    stop(name, ' is not self-contained.  It refers to ',
         paste(bad, collapse=', '),
         ', which ', if(length(bad) == 1) 'is' else 'are',
         ' not an argument of the function, a variable the function creates,',
         ' or an object in a package on the search path.',
         '  Supply needed values as argument defaults, e.g. formals(',
         name, ')$', bad[1], ' <- ', bad[1],
         ', or use pkg::name for package objects.')
  f
}
