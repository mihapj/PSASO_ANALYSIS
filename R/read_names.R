#' Read participant names from the data file names
#'
#' @param nume_fisiere
#' list of the files containing paths (character)
#'
#' @returns name_participants: character
#' m:numeric
#'
#'
#' @examples
#' \dontrun{
#'   read_names
#' }
read_names <- function(nume_fisiere){

  m  <- length(nume_fisiere)

  name_participants <- data.frame(matrix(0,m,1))

  for (i in 1:m){

    name_participants[i,1] <- substring(nume_fisiere[i], 8, 14)

  }
  return(list(unique(name_participants),m))
}

