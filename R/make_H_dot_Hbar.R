#' Quaternion actions (ratio operations)
#'
#' @param Cap_ZA matrix
#' @param Cap_ZB matrix
#'
#' @returns list of vectors
#' @export
#'
#' @examples
#' \dontrun{
#'   make_H_dot_Hbar
#' }
make_H_dot_Hbar <- function(Cap_ZA,Cap_ZB){
  #if (dim(Cap_ZA)[2]==4){Cap_ZA <- t(Cap_ZA)}
  #if (dim(Cap_ZB)[2]==4){Cap_ZB <- t(Cap_ZB)}
  ##q instaed of 4
  t1 <- Cap_ZA[4,]
  x1 <- Cap_ZA[1,]
  y1 <- Cap_ZA[2,]
  z1 <- Cap_ZA[3,]

  t2 <- Cap_ZB[4,]
  x2 <- Cap_ZB[1,]
  y2 <- Cap_ZB[2,]
  z2 <- Cap_ZB[3,]

  aH1_H2bar <-matrix(0,ncol=4,nrow=dim(Cap_ZA)[2])
  aH2bar_H1 <- matrix(0,ncol=4,nrow=dim(Cap_ZA)[2])
  aH2_H1bar <- matrix(0,ncol=4,nrow=dim(Cap_ZA)[2])
  aH1bar_H2 <- matrix(0,ncol=4,nrow=dim(Cap_ZA)[2])

  for (dd in (1:dim(Cap_ZA)[2])){
    aH1_H2bar[dd,] <- (t1[dd]*t2[dd]+x1[dd]*x2[dd]+y1[dd]*y2[dd]+z1[dd]*z2[dd])*c(0,0,0,1)+
      (-t1[dd]*x2[dd]+x1[dd]*t2[dd]-y1[dd]*z2[dd]+z1[dd]*y2[dd])*c(1,0,0,0)+
      (-t1[dd]*y2[dd]+y1[dd]*t2[dd]+x1[dd]*z2[dd]-z1[dd]*x2[dd])*c(0,1,0,0)+                   (-t1[dd]*z2[dd]+z1[dd]*t2[dd]-x1[dd]*y2[dd]+y1[dd]*x2[dd])*c(0,0,1,0)
    aH2bar_H1[dd,] <- (t1[dd]*t2[dd]+x1[dd]*x2[dd]+y1[dd]*y2[dd]+z1[dd]*z2[dd])*c(0,0,0,1)+
      (-t1[dd]*x2[dd]+x1[dd]*t2[dd]+y1[dd]*z2[dd]-z1[dd]*y2[dd])*c(1,0,0,0)+                   (-t1[dd]*y2[dd]+y1[dd]*t2[dd]-x1[dd]*z2[dd]+z1[dd]*x2[dd])*c(0,1,0,0)+
      (-t1[dd]*z2[dd]+z1[dd]*t2[dd]+x1[dd]*y2[dd]-y1[dd]*x2[dd])*c(0,0,1,0)
    aH2_H1bar[dd,] <- (t2[dd]*t1[dd]+x2[dd]*x1[dd]+y2[dd]*y1[dd]+z2[dd]*z1[dd])*c(0,0,0,1)+
      (-t2[dd]*x1[dd]+x2[dd]*t1[dd]-y2[dd]*z1[dd]+z2[dd]*y1[dd])*c(1,0,0,0)+
      (-t2[dd]*y1[dd]+y2[dd]*t1[dd]+x2[dd]*z1[dd]-z2[dd]*x1[dd])*c(0,1,0,0)+
      (-t2[dd]*z1[dd]+z2[dd]*t1[dd]-x2[dd]*y1[dd]+y2[dd]*x1[dd])*c(0,0,1,0)
    aH1bar_H2[dd,] <- (t2[dd]*t1[dd]+x2[dd]*x1[dd]+y2[dd]*y1[dd]+z2[dd]*z1[dd])*c(0,0,0,1)+
      (-t2[dd]*x1[dd]+x2[dd]*t1[dd]+y2[dd]*z1[dd]-z2[dd]*y1[dd])*c(1,0,0,0)+                   (-t2[dd]*y1[dd]+y2[dd]*t1[dd]-x2[dd]*z1[dd]+z2[dd]*x1[dd])*c(0,1,0,0)+                   (-t2[dd]*z1[dd]+z2[dd]*t1[dd]+x2[dd]*y1[dd]-y2[dd]*x1[dd])*c(0,0,1,0)
  }

  H1_H2bar <- cbind(aH1_H2bar[,1],aH1_H2bar[,2],aH1_H2bar[,3],aH1_H2bar[,4])
  H2bar_H1 <- cbind(aH2bar_H1[,1],aH2bar_H1[,2],aH2bar_H1[,3],aH2bar_H1[,4])
  H2_H1bar <- cbind(aH2_H1bar[,1],aH2_H1bar[,2],aH2_H1bar[,3],aH2_H1bar[,4])
  H1bar_H2 <- cbind(aH1bar_H2[,1],aH1bar_H2[,2],aH1bar_H2[,3],aH1bar_H2[,4])



  return(list(H1_H2bar,H2bar_H1,H2_H1bar,H1bar_H2))

}


