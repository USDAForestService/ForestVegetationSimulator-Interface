#' Get the version of the loaded FVS shared library
#'
#' @return a character string: the release tag and the GitHub organization the
#'   library was built from, e.g. "2027.1.1 (USDAForestService)". A build
#'   that isn't on a release tag adds the commits since the tag and the
#'   commit hash, e.g. "2027.1.0-1-gc2105365", and one built from a tree with
#'   uncommitted changes ends in "-dirty".
#' @examples
#'    #edit fvsLoad to reflect where FVSbin is stored on your system.
#'    fvsLoad(bin="FVSbin",fvsProgram="FVSie")
#'    fvsGetVersion()
#' @export
fvsGetVersion <-
function()
{
  # 64 is FVS_VERSION_BUFLEN in base/version.f90 of the FVS source
  ans = .Fortran("fvsGetVersion",raw(64),as.integer(64),nch=as.integer(0),
                 PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)
  rawToChar(ans[[1]][seq_len(ans$nch)])
}
