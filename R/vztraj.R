#' Compute projective shape coordinates
#' @param B matrix
#'
#' @returns list of matrices
#'
#'
#' @importFrom wordspace colNorms
#' @export
#' @examples
#' \dontrun{
#'   vztraj
#' }
vztraj <- function(B) {
  #function(B,q)
  if (dim(B)[1]< dim(B)[2]){ B <- t(B)}


  M1 <- cbind(B,rep(1,dim(B)[1]))


  M2 <- t(M1)

  M3 <- cbind(M2[,1],M2[,2],M2[,3],M2[,4])

  M4 <- solve(M3)

  V <- M4 %*% M2[,5:dim(M2)[2]]
  ###COMPUTE THE COORDINATES W.R.T. THE FRAME 1-5
  #
  W <- V[,2:dim(V)[2]]/V[,1]

  ##NORMALIZATION OF THE PROJECTIVE SHAPE COORDINATES
  Z <- t(W)/colNorms(W)
  return(list(V,t(Z)))
}
