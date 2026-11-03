#' Plot the path extrinsic means on the sphere centered on mu_Z
#'
#' @param B matrix
#' @param mu_Z matrix
#'
#' @returns plot
#'
#' @import ggplot2
#'
#' @import rotations
#' @import grDevices
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   plot_extrinsic_mean
#' }
plot_extrinsic_mean <- function(B, mu_Z){
  no_points <- dim(B)[2]

  jitter <- position_jitter(width = 0.2, height = 0.2, seed = 0)
  Rsctr <-  as.Q4(t(B))

  ctrplot <- plot(x = Rsctr, center=as.Q4(mu_Z),col=c(1,2,3),label_points= c(1:no_points),size=0.8)
return(ctrplot)
}
