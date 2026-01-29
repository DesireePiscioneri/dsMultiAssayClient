#' @title Remove biological units with missing values from a MultiAssayExperiment object; client-side
#' 
#' @description For each assay of a given MultiAssayExperiment object, it removes biological units
#' containing at least one NA.
#' 
#' @param MultiAssay a MultiAssayExperiment object;
#' @param coldatafilt logical Whether to filter also colData (default is FALSE);
#' @param datasources A list of DataSHIELD connections. 
#'
#' @return Assign a filtered MultiAssayExperiment object to the server.
#' @export

ds.MultiAssay_check_missing_data <- function(MultiAssay, coldatafilt = FALSE, datasources = NULL){
  
  if (is.null(datasources)) {
    datasources <- DSI::datashield.connections_find()
  }
  
  res <- paste0("MultiAssay_check_missing_dataDS(", MultiAssay, ", ", coldatafilt, ")")
  result <- DSI::datashield.assign.expr(datasources, 'samplesNAfiltered_MA', res)
  return(result)
  
}
