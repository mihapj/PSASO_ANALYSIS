#' Hotelling's one sample test for extrinsic mean equality with mu_Z
#'
#' @param B list of lists
#' @param mu_Z matrix or data frame
#' @param alpha numerics
#'
#' @returns list of vectors, matrix, matrix,matrix, value
#' @export
#'
#' @examples
#' \dontrun{
#'  onesample_test
#' }
onesample_test <- function(B,mu_Z,alpha){
  #pos_landmarks
  # If testing X times Y inverse
  # then set choice = 1
  # If testing Y inverse times X
  # then set choice = 2
  # If testing Y times X inverse
  # then set choice = 3
  # If testing X inverse times Y
  # then set choice = 4

  #choice = 1


  m <- 3
  # sample size
  q <- dim(B[[1]])[2]

  # no of landmarks
  n1 <- length(B)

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



  C <- list(list(list()))

  GJ <- list(list())

  G <- matrix(0,m*q,m*q)

  muD <- matrix(0,1,(m*q))

  for (k in 1:n1){
    C[[k]] <- list(list())

    for (r in 1:q){

      C[[k]][[r]] <- list()

      for (s in 1:q){

        #GJ[[r]][[s]] <- matrix(0,m,m)
        C[[k]][[r]][[s]] <- matrix(0,m,m)
        C[[k]][[r]][[s]] <- ((t(Y[[r]][[2]][,1:m])*B[[k]][,r]) %*% t(t(Y[[s]][[2]][,1:m])*B[[k]][,s])) * drop((t(Y[[r]][[2]][,(m+1)]) %*% B[[k]][,r]) *  (t(Y[[s]][[2]][,(m+1)]) %*% B[[k]][,s]))



      }
    }
  }


  for (r in 1:q){

    GJ[[r]] <- list()

    for (s in 1:q){

      GJ[[r]][[s]] <-matrix(0,m,m)

      for (k in 1:n1){
        GJ[[r]][[s]] <- GJ[[r]][[s]]+ ((Y[[r]][[1]][m+1] - Y[[r]][[1]][1:m])^(-1) %*% t(Y[[s]][[1]][m+1]-t(Y[[s]][[1]])[1:m])^(-1)*C[[k]][[r]][[s]])
      }
      GJ[[r]][[s]] <- GJ[[r]][[s]]/n1
    }
  }


    HotellingT4 <- matrix(0,q,1)
    chord_distance_projective_shapes <- matrix(0,q,1)
    Rej_matrix <- matrix(0,1,q)

    for (r in 1:q){
      HotellingT4[r,1] <- n1*(mu_Z[,r]%*%Y[[r]][[2]][,1:m])%*%GJ[[r]][[r]]%*%t(mu_Z[,r]%*%Y[[r]][[2]][,1:m])
      xx <- make_H_dot_Hbar (as.matrix(Y_hat[,r]),as.matrix(mu_Z[,r] ))[[1]]
      chord_distance_projective_shapes[r,1] <-  sum(diag(xx%*% t(xx)))

      if (HotellingT4[r,1] > qchisq(alpha, df=m, lower.tail = FALSE)){

        print(paste("reject the null hypothesis for the equality of the extrinsic mean of landmark",colnames(B[[1]])[r]," with treasure projective shape"))
        Rej_matrix[1,r] <- 1

  }else if (HotellingT4[r,1] < qchisq(alpha, df=m, lower.tail = FALSE)) {print(paste("do not reject the null hypothesis for the equality of the extrinsic mean of landmark",colnames(B[[1]])[r]," with treasure projective shape")) }


  }
  colnames(Y_hat) <- colnames(B[[1]])
  rownames (HotellingT4) <- colnames(B[[1]])
  rownames(chord_distance_projective_shapes) <- colnames(B[[1]])
  colnames(Rej_matrix) <- colnames(B[[1]])
  return(list(HotellingT4,Y_hat,chord_distance_projective_shapes,Rej_matrix,n1))
}
