#' Extract Experiments from a MultiAssayExperiment; client-side
#'
#' Given a MultiAssayExperiment object, the function returns the corresponding ExperimentList 
#' containing the experiments data.
#' 
#' @param Multiassay  A MultiAssayExperiment object.
#' @param datasources A list of DataSHIELD connections.  
#' @return A list of experiment names from each connection
#' 
#' @export

ds.experiments <- function(Multiassay, datasources = NULL){
  
  if (is.null(datasources)) {
    datasources <- DSI::datashield.connections_find()
  }
  
  result <- DSI::datashield.aggregate(conns = datasources, 
                            expr = paste0("experimentsDS(", Multiassay, ")"))
  return(result)
  
}

