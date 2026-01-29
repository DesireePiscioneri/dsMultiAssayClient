#' Filter a MultiAssayExperiment; client-side
#'
#' Given a MultiAssayExperiment object, the function retains the columns present across all experiments
#' and creates a new filtered MultiAssayExperiment object on the server.
#' 
#' @param Multiassay A MultiAssayExperiment object;
#' @param datasources A list of DataSHIELD connections. 
#' 
#' @return Assign a MultiAssayExperiment object to the server named 'FilteredMA'.
#' @export
#' 
ds.filterCompleteCases <- function(MultiAssay, datasources = NULL){
  
  if (is.null(datasources)) {
    datasources <- DSI::datashield.connections_find()
  }
  
  result <- DSI::datashield.assign.expr(conns = datasources, 'FilteredMA',
                                      expr = paste0("filterCompleteCasesDS(", MultiAssay, ")"))
  return(result)
  
}