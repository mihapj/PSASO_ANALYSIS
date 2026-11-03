#' REARRANGE ONE TRAJECTORY AS A DATAFRAME
#'
#' @param data_all data frame or matrix
#'
#' @returns data frame or matrix
#' @export
#'
#' @examples
#' \dontrun{
#'   read_path
#' }
read_path <- function(data_all){

  L <- length(data_all)
  n <- L/4

  data_coord <- data.frame(matrix(ncol=4,nrow=n))

  for (j in 1:n){

    data_coord[j,] <- data_all[(4*(j-1)+1):(4*j)]

  }
  return(data_coord)
}

