#' Get the build provenance of the loaded FVS shared library
#'
#' @return a named character vector:
#'  \tabular{cl}{
#'    version \tab Release tag, as returned by \link{fvsGetVersion} without the organization \cr
#'    org     \tab GitHub organization of the source repository \cr
#'    remote  \tab URL of the source repository \cr
#'    branch  \tab Branch the library was built from \cr
#'    commit  \tab Short commit hash; ends in "-dirty" if the tree had uncommitted changes \cr
#'    date    \tab Commit date, as YYYYMMDD \cr}
#'   A value is "unknown" when the library was built outside a git checkout.
#' @examples
#'    #edit fvsLoad to reflect where FVSbin is stored on your system.
#'    fvsLoad(bin="FVSbin",fvsProgram="FVSie")
#'    fvsGetBuildInfo()
#'    fvsGetBuildInfo()["commit"]
#' @export
fvsGetBuildInfo <-
function()
{
  # 512 is FVS_BUILDINFO_BUFLEN in base/version.f90 of the FVS source
  ans = .Fortran("fvsGetBuildInfo",raw(512),as.integer(512),nch=as.integer(0),
                 PACKAGE=get(".FVSLOADEDLIBRARY",envir=.GlobalEnv)$pgm)
  # "Label: value" lines, which read.dcf parses
  info = read.dcf(textConnection(rawToChar(ans[[1]][seq_len(ans$nch)])))[1,]
  setNames(info,tolower(names(info)))
}
