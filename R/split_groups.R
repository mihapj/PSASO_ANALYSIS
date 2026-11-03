#' Split a data frame into groups (all, CTR, MCI, DAT)
#' @param name_participants character
#' @param groupid character
#'
#' @returns a list of grouped data frames
#' @export
#'
#' @examples
#' \dontrun{
#'   split_groups
#' }
split_groups <- function(name_participants,groupid){

  ids <- unique(name_participants[name_participants[,1]%in%groupid$id, ])


  CTRids <- as.character(intersect(name_participants[,1],factor(unique(groupid[groupid$group == "CTR","id"]))))
  MCIids <- as.character(intersect(name_participants[,1],factor(unique(groupid[groupid$group == "MCI","id"]))))
  DATids <- as.character(intersect(name_participants[,1],factor(unique(groupid[groupid$group == "DAT","id"]))))

  return(list(ids=ids, CTRids=CTRids, MCIids=MCIids,DATids=DATids))
}
