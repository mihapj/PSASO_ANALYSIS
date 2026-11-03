#' PROJECTIVE COORDINATES FOR MULTIPLE PATHS IN MYFILES
#' @param myfiles list of lists
#' @param mylandmarks data frame
#' @param pos_landmarks vector
#'
#' @returns A list of matrices
#' @export
#'
#' @examples
#' \dontrun{
#'  VZ_projcoord
#' }
VZ_projcoord <- function(myfiles,mylandmarks,pos_landmarks){

  A <- list(list())
  V  <- list(list())
  Z <- list(list())
  a <- length(myfiles) # no of learning trials, max no of populations to compare


  for (j in 1:a){
    #LEARNING TRIAL: j
    A[[names(myfiles)[j]]] <- traj_coord(myfiles[[names(myfiles)[j]]],mylandmarks)
    n <- length(A[[names(myfiles)[j]]])
    V[[names(myfiles)[j]]] <- list()
    Z[[names(myfiles)[j]]] <- list()
    for (k in 1:n){
      V[[names(myfiles)[j]]][[k]] <- vztraj(A[[names(myfiles)[j]]][[k]])[[1]][,pos_landmarks]
      #normalized
      Z[[names(myfiles)[j]]][[k]] <- vztraj(A[[names(myfiles)[j]]][[k]])[[2]][,pos_landmarks]

    }



  }
  V <- V[-1]
  Z <- Z[-1]
  #A list of matrices with projective shape coordinates (Z normalized)
  C <- list(V,Z)

  return(C)
}

