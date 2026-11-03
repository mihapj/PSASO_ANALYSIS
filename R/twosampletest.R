#'  Hotelling's independent two sample test for extrinsic mean equality
#' @param B1 list of lists
#' @param B2 list of lists
#' @param ll numerics
#' @param alpha numerics
#'
#' @returns list of vector, matrix, matrix, matrix, numerics, numerics
#' @export
#'
#' @examples
#' \dontrun{
#'   twosample_test
#' }
twosample_test <- function(B1,B2,ll=1,alpha){
  #pos_landmarks
  # If testing X times Y inverse
  # then set ll = 1
  # If testing Y inverse times X
  # then set ll = 2
  # If testing Y times X inverse
  # then set ll = 3
  # If testing X inverse times Y
  # then set ll = 4


  m <- 3
  # sample size
  if (dim(B1[[1]])[2] != dim(B2[[1]])[2]){stop("not the same number of landmarks")}
  # no of landmarks
  q <- dim(B1[[1]])[2]


  n1 <- length(B1)
  n2 <- length(B2)

  XXT1 <- list(list())
  XXT2 <- list(list())

  J1 <- list()
  Y1 <- list(list())

  J2 <- list()
  Y2 <- list(list())

  #
  #     inv_GG_J4 <- list()
  #     HotellingT4 <- list()
  #     Y_bar_jkn <- list()

  Y_hat1 <- matrix(0,m+1,q)
  Y_hat2 <- matrix(0,m+1,q)

  for (l in 1:q){
    Y1[[l]] <- list()
    J1[[l]] <- matrix(0,(m+1),(m+1))
    XXT1[[l]] <- list()

    Y2[[l]] <- list()
    J2[[l]] <- matrix(0,(m+1),(m+1))
    XXT2[[l]] <- list()

    for (k in 1:n1){

      XXT1[[l]][[k]] <- matrix(0,m+1,m+1)
      XXT1[[l]][[k]] <- B1[[k]][,l]%*% t(B1[[k]][,l])
      J1[[l]] <- (XXT1[[l]][[k]]/n1) + J1[[l]]
    }


    for (k in 1:n2){

      XXT2[[l]][[k]] <- matrix(0,m+1,m+1)
      XXT2[[l]][[k]] <- B2[[k]][,l]%*% t(B2[[k]][,l])
      J2[[l]] <- (XXT2[[l]][[k]]/n1) + J2[[l]]
    }

    Y1[[l]] <- eigen(J1[[l]])

    ord <- sort(Y1[[l]][[1]],index.return	=TRUE)
    Y1[[l]][[1]] <- Y1[[l]][[1]][ord$ix]
    Y1[[l]][[2]] <- Y1[[l]][[2]][,ord$ix]
    Y_hat1[,l] <- Y1[[l]][[2]][,m+1]


    Y2[[l]] <- eigen(J2[[l]])

    ord <- sort(Y2[[l]][[1]],index.return	=TRUE)
    Y2[[l]][[1]] <- Y2[[l]][[1]][ord$ix]
    Y2[[l]][[2]] <- Y2[[l]][[2]][,ord$ix]
    Y_hat2[,l] <- Y2[[l]][[2]][,m+1]#/norm(as.matrix(Y[[l]][[2]][,1]))

  }


  C1 <- list(list(list()))



  C2 <- list(list(list()))
  GJ <- list(list())
  GJ1 <- list(list())
  GJ2 <- list(list())

  G <- matrix(0,m*q,m*q)

  muD <- matrix(0,1,(m*q))

  for (k in 1:n1){
    C1[[k]] <- list(list())

    for (r in 1:q){

      C1[[k]][[r]] <- list()

      for (s in 1:q){

        C1[[k]][[r]][[s]] <- matrix(0,m,m)
        C1[[k]][[r]][[s]] <- ((t(Y1[[r]][[2]][,1:m])*B1[[k]][,r]) %*% t(t(Y1[[s]][[2]][,1:m])*B1[[k]][,s])) * drop((t(Y1[[r]][[2]][,(m+1)]) %*% B1[[k]][,r]) *  (t(Y1[[s]][[2]][,(m+1)]) %*% B1[[k]][,s]))



      }
    }
  }

  for (k in 1:n2){
    C2[[k]] <- list(list())

    for (r in 1:q){

      C2[[k]][[r]] <- list()

      for (s in 1:q){

        C2[[k]][[r]][[s]] <- matrix(0,m,m)
        C2[[k]][[r]][[s]] <- ((t(Y2[[r]][[2]][,1:m])*B2[[k]][,r]) %*% t(t(Y2[[s]][[2]][,1:m])*B2[[k]][,s])) * drop((t(Y2[[r]][[2]][,(m+1)]) %*% B2[[k]][,r]) *  (t(Y2[[s]][[2]][,(m+1)]) %*% B2[[k]][,s]))



      }
    }
  }


  for (r in 1:q){
    GJ[[r]] <- list()
    GJ1[[r]] <- list()
    GJ2[[r]] <- list()

    for (s in 1:q){

      GJ1[[r]][[s]] <-matrix(0,m,m)

      for (k in 1:n1){
        GJ1[[r]][[s]] <- GJ1[[r]][[s]]+ ((Y1[[r]][[1]][m+1] - Y1[[r]][[1]][1:m])^(-1) %*% t(Y1[[s]][[1]][m+1]-t(Y1[[s]][[1]])[1:m])^(-1)*C1[[k]][[r]][[s]])
      }
      GJ1[[r]][[s]] < GJ1[[r]][[s]]/n1
      GJ2[[r]][[s]] <-matrix(0,m,m)
      for (k in 1:n2){
        GJ2[[r]][[s]] <- GJ2[[r]][[s]]+ ((Y2[[r]][[1]][m+1] - Y2[[r]][[1]][1:m])^(-1) %*% t(Y2[[s]][[1]][m+1]-t(Y2[[s]][[1]])[1:m])^(-1)*C2[[k]][[r]][[s]])
      }
      GJ2[[r]][[s]] <- GJ2[[r]][[s]]/n2
      GJ[[r]][[s]] <- GJ1[[r]][[s]] + GJ2[[r]][[s]]
    }
  }



    HotellingT4 <- matrix(0,q,1)
    chord_distance_projective_shapes <- matrix(0,q,1)
    Rej_matrix <- matrix(0,1,q)
    hhbarl <- matrix(0,q,m+1)
    #L_delta <- rep(1,m)
    for (r in 1:q){

      hhbarl[r,] <- make_H_dot_Hbar(as.matrix(Y1[[r]][[2]][,1]),as.matrix(Y2[[r]][[2]][,1]))[[ll]] #make_H_dot_H(make_Hinv(Y1[[r]][[2]][,1]),Y2[[r]][[2]][,1])
      #make_H_dot_Hbar_new (matrix(Y1[[r]][[2]][,1], nrow=4),matrix(Y2[[r]][[2]][,1],nrow=4))[[ll]]
      #muD[,(1+(r-1)*m):(r*m)] <- hhbarl[1:m]/hhbarl[m+1]
      HotellingT4[r,1] <- (n1+n2)*(hhbarl[r,1:m]/hhbarl[r,m+1])%*%GJ[[r]][[r]]%*%as.matrix(hhbarl[r,1:m]/hhbarl[r,m+1])
      xx <- (hhbarl[r,1:m]/hhbarl[r,m+1])
      chord_distance_projective_shapes[r,1] <- sum(diag(xx%*% t(xx)))
      #beta <- alpha/q
      if (HotellingT4[r,1] > qchisq(alpha, df=m, lower.tail = FALSE)){

        print(paste("reject the null hypothesis for the equality of the control extrinsic mean of landmark",colnames(B1[[1]])[r], "with disease"))
        Rej_matrix[1,r] <- 1

      }else if (HotellingT4[r,1] < qchisq(alpha, df=m, lower.tail = FALSE)) {print(paste("do not reject the null hypothesis for the equality of the control extrinsic mean of landmark",colnames(B1[[1]])[r], "with disease " )) }


    }
    rownames (hhbarl) <- colnames(B1[[1]])
    rownames (HotellingT4) <- colnames(B1[[1]])
    rownames(chord_distance_projective_shapes) <- colnames(B1[[1]])
    colnames(Rej_matrix) <- colnames(B1[[1]])
  return(list(HotellingT4,hhbarl,chord_distance_projective_shapes,Rej_matrix,n1,n2,ll))
}
