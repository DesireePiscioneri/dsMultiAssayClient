#' @title Create a MultiAssayExperiment Object; client-side
#' 
#' @description Given a list of experiments, optional colData, sampleMap and metadata, the function constructs a MultiAssayExperiment object. 
#' It can also integrate data from an input data frame, extracting colData and splitting the remaining data into multiple assays based on factor levels.
#' 
#' @param exp A list or ExperimentList of experiments;
#' @param df Optional data frame to be processed into colData and new assays;
#' @param df_col character, the column name in `df` containing biological units identifiers;
#' @param colD dataframe with characteristics of biological units;
#' @param levels_col character, the column in `df` used to split data into multiple assays;
#' @param level optional Vector of specific levels to be extracted from `levels_col`;
#' @param sampleMap A data frame of assay names, sample identifiers, and colname samples;
#' @param metadata Optional list of metadata;
#' @param drops Optional list for dropping elements;
#' @param datasources A list of DataSHIELD connections.
#' 
#' @return Assign a MultiAssayExperiment object to the server named 'MA'.
#'
#' @export

ds.MultiAssay <- function(exp, df = NULL, df_col = NULL, colD = NULL, 
                          levels_col = NULL, level = NULL, sampleMap = NULL,
                          metadata = list(), drops = list(), datasources = NULL) {
  
  if (is.null(datasources)) {
    datasources <- DSI::datashield.connections_find()
  }
  
  if (is.character(exp)) exp <- as.symbol(exp)
  if (is.character(df)) df <- as.symbol(df)
  if (is.character(colD)) colD <- as.symbol(colD)
  if (is.character(sampleMap)) sampleMap <- as.symbol(sampleMap)
  if (is.character(metadata)) metadata <- as.symbol(metadata)
  if (is.character(drops)) drops <- as.symbol(drops)
  
  cally <- call("MultiAssayDS", exp, df, df_col, colD, levels_col, level, sampleMap, metadata, drops)
  result <- DSI::datashield.assign.expr(datasources, 'MA', cally)
  
  return(result)
}
