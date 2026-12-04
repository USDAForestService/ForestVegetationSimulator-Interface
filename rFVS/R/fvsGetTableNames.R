#' Get the names of the output tables held in memory
#'
#' Lists the output database tables that FVS holds in memory when memory
#' mode is on (see \link{fvsSetMemoryTables}).
#'
#' @return a character vector of table names, empty if no table has been
#'   written yet, or NULL if memory mode is off.
#' @examples
#'    #edit fvsLoad to reflect where FVSbin is stored on your system.
#'    fvsLoad(bin="FVSbin",fvsProgram="FVSie")
#'    fvsSetMemoryTables(TRUE)
#'    fvsSetCmdLine("--keywordfile=base.key")
#'    fvsRun(6,-1)
#'    fvsGetTableNames()
#' @export
fvsGetTableNames <-
function()
{
  # the first call returns the buffer size needed (rtnCode 2)
  nch = as.integer(1)
  repeat
  {
    ans = .Fortran("fvsTableList",raw(nch),nch=nch,as.integer(0),
                   rtnCode=as.integer(0),
                   PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)
    if (ans$rtnCode != 2) break
    nch = ans$nch
  }
  if (ans$rtnCode != 0) return(NULL)
  .fvsSplit0(ans[[1]],ans$nch)
}
