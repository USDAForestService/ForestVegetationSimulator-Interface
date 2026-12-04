#' Clear an output table held in memory
#'
#' Drops the table and its rows; the next FVS write to the table creates it
#' again. See \link{fvsSetMemoryTables} and \link{fvsGetTable}.
#'
#' @param name the table name, as returned by \link{fvsGetTableNames}.
#' @return 0 if the table was cleared, 1 if it doesn't exist or memory mode is
#'   off, 4 if name is empty or longer than 64 characters (invisible).
#' @examples
#'    #edit fvsLoad to reflect where FVSbin is stored on your system.
#'    fvsLoad(bin="FVSbin",fvsProgram="FVSie")
#'    fvsSetMemoryTables(TRUE)
#'    fvsSetCmdLine("--keywordfile=base.key")
#'    fvsRun(6,-1)
#'    # read the rows written so far, then clear them so the next read
#'    # returns only rows written after this point
#'    summary = fvsGetTable("FVS_Summary2")
#'    fvsClearTable("FVS_Summary2")
#' @export
fvsClearTable <-
function(name)
{
  nm = charToRaw(name)
  invisible(.Fortran("fvsClearTable",nm,length(nm),rtnCode=as.integer(0),
            PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)$rtnCode)
}
