#' Compute the extrinsic mean as a vector corresponding to the landmarks from the list of paths in B
#'
#' @param B list of lists
#'
#' @returns A vector
#' @export
#'
#' @examples
#' \dontrun{
#'   extrinsic_mu
#' }
extrinsic_mu <- function(B){
  #pos_landmarks


  m <- 3
  # sample size
  q <- dim(B[[1]])[2]

  # no of landmarks
  n1 <- length(B)#size(B)[2]

  XXT <- list(list())

  J <- list()
  Y <- list(list())



  Y_hat <- matrix(0,m+1,q)

  for (l in 1:q){
    Y[[l]] <- list()
    J[[l]] <- matrix(0,(m+1),(m+1))
    XXT[[l]] <- list()

    for (k in 1:n1){

      XXT[[l]][[k]] <- matrix(0,m+1,m+1)
      XXT[[l]][[k]] <- B[[k]][,l]%*% t(B[[k]][,l])
      J[[l]] <- (XXT[[l]][[k]]/n1) + J[[l]]
    }

    Y[[l]] <- eigen(J[[l]])

    ord <- sort(Y[[l]][[1]],index.return	=TRUE)
    Y[[l]][[1]] <- Y[[l]][[1]][ord$ix]
    Y[[l]][[2]] <- Y[[l]][[2]][,ord$ix]
    Y_hat[,l] <- Y[[l]][[2]][,m+1]#/norm(as.matrix(Y[[l]][[2]][,1]))

  }

  colnames(Y_hat) <- colnames(B[[1]])
  return(Y_hat)
}
