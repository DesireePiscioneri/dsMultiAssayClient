#' @title Remove Features with missing values exceeding a given threshold; client-side.
#' 
#' @description For each assay of a given MultiAssayExperiment object, it removes features containing NA over a given threshold.
#'
#' @param MultiAssay A MultiAssayExperiment object;
#' @param vect_thr Vector of thresholds;
#' @param coldata_thr Integer indicating the threshold to be applied to colData (default 0);
#' @param datasources A list of DataSHIELD connections.  
#'
#' @return Assign a filtered MultiAssayExperiment object to the server.
#' @export

ds.MultiAssay_preprocess_data <- function(MultiAssay, vect_thr, coldata_thr = 0, datasources = NULL){
  
  if (is.null(datasources)) {
    datasources <- DSI::datashield.connections_find()
  }
  
  vect_thr_str <- paste(deparse(vect_thr), collapse = "")
  res <- paste0("MultiAssay_preprocess_dataDS(", MultiAssay, ", ", vect_thr_str, ", ", coldata_thr, ")")
  result <- DSI::datashield.assign.expr(datasources, 'FeaturesNAfiltered_MA', res)
  
  return(result)
  
}