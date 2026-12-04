# The first n bytes of a raw buffer from FVS, where each string ends in
# char(0), as a character vector. Used by fvsGetTableNames and fvsGetTable.
.fvsSplit0 <-
function(buf,n)
{
  x = buf[seq_len(n)]
  readBin(x,character(),n=sum(x == as.raw(0)))
}
