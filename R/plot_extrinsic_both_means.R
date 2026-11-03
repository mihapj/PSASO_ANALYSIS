#' Plot the path extrinsic means of two groups on the sphere centered on mu_Z
#'
#' @param B matrix
#' @param C matrix
#' @param mu_Z matrix
#' @param no_trials numerics
#'
#' @import ggplot2
#'
#' @import rotations
#' @import grDevices
#' @returns plot
#' @export
#'
#' @examples
#' \dontrun{
#'   plot_extrinsic_both_means
#' }
plot_extrinsic_both_means <- function(B,C,mu_Z,no_trials){

  jitter <- position_jitter(width = 0.2, height = 0.2, seed = 0)
  Rsctrdis <-  as.Q4(t(cbind(B,C)))

  cdf <-c( rep("CTR",no_trials),rep("DIS",no_trials))
  #col="blue"
  ctrdisplot <- plot(x = Rsctrdis, center=as.Q4(mu_Z[,j]),col=1:2,label_points= cdf,size=0.8)

  return(ctrdisplot)

}
