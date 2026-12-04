#' Turn FVS memory mode on or off
#'
#' In memory mode, FVS writes its output database tables to an in-memory
#' database instead of a file: keywords such as DSNOut create no file, and the
#' tables are read with \link{fvsGetTableNames} and \link{fvsGetTable}. Tables
#' accumulate over all the stands in a run, each stand with its own CaseID,
#' until they are cleared with \link{fvsClearTable}.
#'
#' Call after \link{fvsLoad} and before \link{fvsSetCmdLine}. Changing the
#' setting closes the output database, so turning memory mode off discards
#' the tables.
#'
#' @param on TRUE to turn memory mode on, FALSE to turn it off.
#' @return NULL (invisible).
#' @examples
#'    #edit fvsLoad to reflect where FVSbin is stored on your system.
#'    fvsLoad(bin="FVSbin",fvsProgram="FVSie")
#'    fvsSetMemoryTables(TRUE)
#'    fvsSetCmdLine("--keywordfile=base.key")
#' @export
fvsSetMemoryTables <-
function(on=TRUE)
{
  .Fortran("fvsSetMemoryTables",as.integer(on),as.integer(0),
           PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)
  invisible()
}
