#' Creates the data frame for classification
#'
#' @param CTRall list of lists
#' @param DISall list of lists
#'
#' @returns A data frame
#' @export
#'
#' @examples
#' \dontrun{
#'   glm_data
#' }
glm_data <- function(CTRall,DISall){

  n2 <- length(DISall)
  n1 <- length(CTRall)
  n <- n1+n2

  no_trials <- length(DISall[[1]])
  q <- length(DISall[[1]][[2]][[1]])

  glm_data <- list()


  for (l in 1:no_trials){
    glm_data[[l]] <- data.frame(matrix(0,nrow=n,ncol=q+1))
    colnames(glm_data[[l]]) <-colnames(CTRall[[1]][[l]][[2]])
    for (k in 1:n1){

      glm_data[[l]][k,1:q] <- CTRall[[k]][[l]][[1]]
      glm_data[[l]][k,q+1] <- 0
      rownames(glm_data[[l]])[k] <- names(CTRall)[k]

    }


    for (k in (1+n1):n){

      glm_data[[l]][k,1:q] <- DISall[[k-n1]][[l]][[1]]
      glm_data[[l]][k,q+1] <- 1
      rownames(glm_data[[l]])[k] <- names(DISall)[k-n1]

    }
    names(glm_data)[l] <- names(DISall[[k-n1]])[l]
    glm_data[[l]][,q+1] <- as.factor(glm_data[[l]][,q+1])
    levels(glm_data[[l]][,q+1]) <- c(0,1)

    colnames(glm_data[[l]])[q+1] <- "group"
}

return(glm_data)

}
