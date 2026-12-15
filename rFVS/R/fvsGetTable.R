#' Get an output table held in memory
#'
#' Reads one of the output database tables that FVS holds in memory when
#' memory mode is on (see \link{fvsSetMemoryTables}). Read tables at a stop
#' point or after the run, and clear them with \link{fvsClearTable} to keep
#' memory use bounded over a long run.
#'
#' @param name the table name, as returned by \link{fvsGetTableNames}, e.g.
#'   "FVS_Summary2".
#' @return a data.frame with the columns in table order and the rows in the
#'   order written, or NULL if the table doesn't exist or memory mode is off.
#'   Columns declared as text are character, all others numeric. NULL values
#'   are returned as NaN in numeric columns and "" in text columns.
#' @examples
#'    #edit fvsLoad to reflect where FVSbin is stored on your system.
#'    fvsLoad(bin="FVSbin",fvsProgram="FVSie")
#'    fvsSetMemoryTables(TRUE)
#'    fvsSetCmdLine("--keywordfile=base.key")
#'    # at every stop, move each table into tables and clear it in FVS
#'    tables = list()
#'    drain = function() for (name in fvsGetTableNames())
#'    {
#'      tables[[name]] <<- c(tables[[name]],list(fvsGetTable(name)))
#'      fvsClearTable(name)
#'    }
#'    while (fvsRun(6,-1) == 0) drain()
#'    drain()
#'    # each tables[[name]] is a list of data frames, one per stop; combine them
#'    summary = do.call(rbind,tables$FVS_Summary2)
#'    # FVS_Compute's columns are the COMPUTE variables, which can differ
#'    # between stands; add any missing columns as NA before using rbind
#'    cols = unique(unlist(lapply(tables$FVS_Compute,names)))
#'    compute = do.call(rbind,lapply(tables$FVS_Compute,function(d)
#'    {
#'      for (col in setdiff(cols,names(d))) d[[col]] = rep(NA,nrow(d))
#'      d[cols]
#'    }))
#' @export
fvsGetTable <-
function(name)
{
  nm = charToRaw(name)
  nch = length(nm)
  dims = .Fortran("fvsTableDims",nm,nch,nrow=as.integer(0),nnum=as.integer(0),
                  ntxt=as.integer(0),rtnCode=as.integer(0),
                  PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)
  if (dims$rtnCode != 0) return(NULL)
  nrow = dims$nrow
  ncol = dims$nnum+dims$ntxt

  # names and types are at most 64 characters (NAMELEN in dbsqlite/dbstables.f)
  bufsize = ncol*as.integer(65)
  cols = .Fortran("fvsTableColumns",nm,nch,ncol,raw(bufsize),ncolch=bufsize,
                  raw(bufsize),bufsize,istxt=integer(ncol),as.integer(0),
                  PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)

  num = .Fortran("fvsTableNum",nm,nch,as.integer(1),nrow,dims$nnum,
                 values=double(max(1,dims$nnum*nrow)),as.integer(0),
                 PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)

  # the first call returns the buffer size needed (rtnCode 2)
  ntextch = as.integer(1)
  repeat
  {
    txt = .Fortran("fvsTableTxt",nm,nch,as.integer(1),nrow,dims$ntxt,
                   raw(ntextch),ntextch=ntextch,rtnCode=as.integer(0),
                   PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)
    if (txt$rtnCode != 2) break
    ntextch = txt$ntextch
  }

  # values come row by row; split them into one vector per column
  byColumn = function(values,n)
    split(values,factor(rep(seq_len(n),nrow),levels=seq_len(n)))
  out = vector("list",ncol)
  out[cols$istxt == 0] = byColumn(num$values[seq_len(dims$nnum*nrow)],dims$nnum)
  out[cols$istxt == 1] = byColumn(.fvsSplit0(txt[[6]],txt$ntextch),dims$ntxt)
  names(out) = .fvsSplit0(cols[[4]],cols$ncolch)
  as.data.frame(out,stringsAsFactors=FALSE,optional=TRUE)
}
