#' Creates a list of the trajectory data
#'
#' @param path character
#' @param nume_fisiere list of characters /file names
#'
#' @returns list of matrices
#' @export
#'
#' @examples
#' \dontrun{
#'   read_list_path
#' }
read_list_path <- function(path,nume_fisiere){
  myfiles <- list()
  myfile_list  <- list()
  setwd(paste(path,nume_fisiere,sep=""))
  temp <-  list.files(path=paste(path,nume_fisiere,sep=""), pattern="*.wmdat")
  myfiles <-  lapply(temp, function(x) scan(x, what="character", sep=NULL))

  myfile_list  <-  lapply(1:length(myfiles),function(j){ read_path(myfiles[[j]])})

  names(myfile_list) <- sapply(1:length(myfiles),function(j){paste("trial",j)})


  return(myfile_list)
}
