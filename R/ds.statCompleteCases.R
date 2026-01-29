#' Statistics of Complete cases in a MultiAssayExperiment; client-side
#' 
#' Given a MultiAssayExperiment object, the function calls the server-side 'statCompleteCasesDS' and returns 
#' the number of complete and incomplete cases.
#'
#' @param Multiassay A MultiAssayExperiment object;
#' @param datasources A list of DataSHIELD connections
#' @return A list of servers with the corresponding frequency table.
#' 
#' @export 

ds.statCompleteCases <- function(MultiAssay, datasources = NULL){
  
  if (is.null(datasources)) {
    datasources <- DSI::datashield.connections_find()
  }
  
  result <- DSI::datashield.aggregate(conns = datasources,
                                        expr = paste0("statCompleteCasesDS(", MultiAssay, ")"))
  return(result)
  
}