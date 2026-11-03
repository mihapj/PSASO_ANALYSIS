#' Orders the landmarks by z-coordinate
#' @param  data.frame of the landmark coordinates
#'
#' @returns  landmarks: data.frame of ordered landmark coordinates
#'          q: number of landmarks
#' @export
#'
#'
#' @examples
#' X <- matrix(c(1 -2772.97, -2610.17000, 226.73224,
#' -3885.64,    -8.34668, 269.87692,
#'  2504.60,   697.70000,  74.43389),ncol=3)
#' Y <- landmarks_choice(X)
#'
landmarks_choice <- function(mylandmarks){
  #choose the projective frame as the largest landmarks (largest z)
  landmarks <-mylandmarks[order(mylandmarks[ , 3], decreasing = T), ]
  q <- dim(mylandmarks)[2]
  return(list(landmarks,q))
}
