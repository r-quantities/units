# paths of the databases in use, with "" for the built-in one
.database <- new.env(parent = emptyenv())
.database$path <- ""

.startup_msg <- function() {
  path <- .database$path
  path[!nzchar(path)] <- "built-in"
  paste0("units database: ", paste(path, collapse = " + "),
         " (udu++ ", ud_version(), ")")
}

.default_database <- function() {
  path <- Sys.getenv("UNITS_DB_PATH")
  if (nzchar(path)) return(path)
  path <- Sys.getenv("UDUNITS2_XML_PATH")
  if (nzchar(path))
    .Deprecated(msg = paste("The environment variable UDUNITS2_XML_PATH is",
                            "deprecated.\nUse UNITS_DB_PATH instead."))
  path
}

# A wrong path in the environment must not prevent the package from loading
.load_default_database <- function() {
  tryCatch(load_units_db(), error = function(e) {
    .warning(conditionMessage(e), "\nUsing the built-in units database ",
             "instead; check the environment variable ",
             if (nzchar(Sys.getenv("UNITS_DB_PATH"))) "UNITS_DB_PATH"
             else "UDUNITS2_XML_PATH", call. = FALSE)
    load_units_db("")
  })
}

#' Load a unit system
#'
#' Load a file with a database of units, instead of the one built in the package
#' or on top of the one in use.
#'
#' Two formats are accepted: the XML of UDUNITS-2, and the one of the built-in
#' database, which is a subset of YAML with a list of prefixes and a list of
#' units (see examples).
#'
#' The package includes a copy of the built-in database, in
#' \code{system.file("share/units.yaml", package = "units")}, to be used as a
#' starting point: copy it somewhere else, modify it and load it. Changes in the
#' original file have no effect on the built-in database.
#'
#' \code{load_units_xml} is deprecated: use \code{load_units_db}, which reads the
#' same files.
#'
#' @param path a path to a file with a database, or \code{""} for the built-in
#' one. By default, the value of the environment variable \code{UNITS_DB_PATH}
#' or, if it is not set, of \code{UDUNITS2_XML_PATH} (deprecated). If none is
#' set, the built-in database.
#'
#' @param add logical; if \code{TRUE}, the units and prefixes of the file are
#' added to the ones in use, and those defined with \code{\link{install_unit}}
#' are kept. Otherwise, they replace them all.
#'
#' @section Adding units:
#' With \code{add = TRUE}, what can be read already keeps its meaning, prefixed
#' units such as \code{km} included:
#' \itemize{
#'   \item If the file defines it again with the same meaning, whatever the
#'     definition, nothing changes. New names and symbols are added.
#'   \item If the file gives it another meaning, it is an error and nothing is
#'     loaded, unless the definition of the unit includes the line
#'     \code{override: yes}. Then, the units defined in terms of it follow the
#'     change. Prefixes cannot be redefined.
#' }
#' These are the rules of \code{\link{install_unit}} too.
#'
#' @section Database at startup:
#' The default value of \code{path} is also what the package loads at startup,
#' so that the environment variables can be set in \file{.Renviron} to always use
#' another database. If the file cannot be read, there is a warning and the
#' built-in database is used.
#'
#' @examples
#' # load a new unit system
#' path <- tempfile(fileext = ".yaml")
#' writeLines("format: 1
#' prefixes:
#'   - names: kilo
#'     symbols: k
#'     value: 1e3
#' units:
#'   - names: [meter, metre]
#'     symbols: m
#'     base: length
#'   - names: foot|feet
#'     symbols: ft
#'     def: 0.3048 m
#' ", path)
#' load_units_db(path)
#' set_units(set_units(1, km), ft)
#' try(set_units(1, rad)) # does not exist
#'
#' # reload the default unit system
#' load_units_db()
#' set_units(1, rad) # works again
#'
#' # add some units to it
#' writeLines("format: 1
#' units:
#'   - names: smoot
#'     def: 1.702 m
#'   - symbols: gal    # it was cm/s^2
#'     def: 1 gallon
#'     override: yes
#' ", path)
#' load_units_db(path, add = TRUE)
#' set_units(set_units(1, smoot), cm)
#' set_units(set_units(1, gal), L)
#' load_units_db()
#'
#' @export
load_units_db <- function(path = .default_database(), add = FALSE) {
  stopifnot(is.logical(add), length(add) == 1, !is.na(add))
  if (add && (missing(path) || !nzchar(path)))
    .stop("a path is needed to add units", type = "definition")
  # for the message, in case the working directory changes
  if (nzchar(path)) path <- normalizePath(path, mustWork = FALSE)
  ud_load(path, add)
  .database$path <- if (add) unique(c(.database$path, path)) else path
  invisible(NULL)
}

#' @rdname load_units_db
#' @export
load_units_xml <- function(path = .default_database()) {
  .Deprecated("load_units_db")
  load_units_db(path)
}
