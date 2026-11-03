#' Compute metrics for classification ("Precision", "Recall", "F1","Sensitivity","Specificity", "Total","Accuracy","Chance_Agreement","Kappa")
#' @param sim_data matrix
#'
#' @returns matrix
#' @export
#'
#' @examples
#' \dontrun{
#'  sim_metrics
#' }
metrics_for_ada <- function(simdata){
  sim_metrics <- matrix(0,nrow=dim(simdata)[1],ncol=9)
  if (all(colnames(simdata) %in% c("TP","TN","FP","FN") )){
    sim_metrics[,1] <- simdata[,"TP"] / (simdata[,"TP"] + simdata[,"FP"])
    sim_metrics[,2] <- simdata[,"TP"] /(simdata[,"TP"]  + simdata[,"FN"] )
    sim_metrics[,3] <-  2 * (sim_metrics[,1] *sim_metrics[,2] )/ (sim_metrics[,1] + sim_metrics[,2])

    sim_metrics[,4]  <-  ifelse((simdata[,"TP"] + simdata[,"FN"]) > 0, simdata[,"TP"] / (simdata[,"TP"] + simdata[,"FN"]), 0)
    sim_metrics[,5] <- ifelse((simdata[,"TN"] + simdata[,"FP"]) > 0, simdata[,"TN"] / (simdata[,"TN"] + simdata[,"FP"]), 0)
  # Kappa elements
    sim_metrics[,6] <- simdata[,"TP"] + simdata[,"TN"] + simdata[,"FP"] + simdata[,"FN"]
    sim_metrics[,7] <- (simdata[,"TP"] + simdata[,"TN"]) / sim_metrics[,6]#Observed_Agreement
    sim_metrics[,8] <- (((simdata[,"TP"] + simdata[,"FN"]) * (simdata[,"TP"]+ simdata[,"FP"])) + ((simdata[,"TN"] + simdata[,"FP"]) * (simdata[,"TN"] + simdata[,"FN"]))) / (sim_metrics[,6]^2)
    sim_metrics[,9] <- (sim_metrics[,7] - sim_metrics[,8]) / (1 - sim_metrics[,8])
    colnames(sim_metrics) <- c("Precision", "Recall", "F1","Sensitivity","Specificity", "Total","Accuracy","Chance_Agreement","Kappa")
  }
  return(sim_metrics)
}
