#' Resample 2-D trajectory in different movement points and compute 3-D trajectory
#'
#' @param trajcoord matrix or data frame
#' @param mylandmarks matrix or data frame
#'
#' @returns list of matrices
#' @export
#'
#' @examples
#' \dontrun{
#'   traj_coord
#' }
traj_coord <- function(trajcoord,mylandmarks) {
  A <- list()
  #
  #keep only different points in the trajectory
  resampled_trajcoord  <- trajcoord[row.names(unique(trajcoord[,1:2])),]

  for (i in 1:dim(resampled_trajcoord )[1]){

    A[[i]] <- as.numeric(t(cbind(resampled_trajcoord[,1:2],rep(0,dim(resampled_trajcoord)[1]))[i,]) )- mylandmarks

  }
  return(A)
}
