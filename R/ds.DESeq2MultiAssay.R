#' @title Differential Gene Expression analysis on a MultiAssayExperiment; client-side
#' 
#' @description  The function performs a non-disclosive Differential Gene Expression Analysis 
#' using \code{DESeq2} package.
#' 
#' @param model formula indicating the condition and other covariates to be ajusted
#' @param MultiAssay a MultiAssayExperiment object
#' @param SE a character string containing the name of a SummarizedExperiment object
#' @param test \code{"Wald"} or \code{"LRT"}
#' @param fitType \code{"parametric"}, \code{"local"}, or \code{"mean"}
#' @param sfType 	\code{"ratio"}, \code{"poscounts"}, or \code{"iterate"}
#' @param reduced a reduced formula for \code{test="LRT"}
#' @param contrast the comparison to extract from the object to build the results table 
#' @param datasources a list of \code{\link{DSConnection-class}} objects  
#' @return Data frame containing the results of the Differential Gene Expression analysis
#' @export
#'

ds.DESeq2MultiAssay <- function(model, MultiAssay, SE, test = "Wald",
                      fitType = "parametric", sfType = "ratio",
                      reduced = NULL, 
                      contrast = NULL, datasources=NULL)
{   
  if (is.null(datasources))
  {
    datasources <-  DSI::datashield.connections_find()
  }
  
  if(is.null(model)){
    stop(" Please provide a valid model formula", call.=FALSE)
  }
  
  vars <- all.vars(model)
  vars<- paste(vars, collapse=",")
  
  if(test != "Wald" & test != "LRT")
  {
    stop("Function argument 'test' has to be either 'Wald' or  'LRT'", call.=FALSE)
  }   
  
  if(fitType != "parametric" & fitType != "local" & fitType != "mean")
  {
    stop("Function argument 'fitType' has to be either 'parametric','local' or 'mean'", call.=FALSE)
  }  
  
  if(sfType != "ratio" & sfType != "poscounts" & sfType != "iterate")
  {
    stop("Function argument 'sfType' has to be either 'ratio', 'poscounts', 'iterate'", call.=FALSE)
  }  
  
  if(!is.null(reduced))
  {
    reduced.term <- attributes(terms(as.formula(reduced)))$term.labels
    
    if (length(reduced.term)==0){
      reduced<-attributes(stats::terms(stats::as.formula(reduced)))$intercept
      reduced<-as.character(reduced)
      
    }else{
      reduced<-all.vars(reduced)
      reduced<-paste(reduced, collapse=",")
    }
  }
  
  if(!is.null(contrast))
  {
    contrast <- paste(contrast, collapse=",")
  }
  # call the server side function
  if (is.character(MultiAssay)) MultiAssay <- as.symbol(MultiAssay)
  calltext <- call("DESeq2MultiAssayDS", vars, MultiAssay, SE, test, fitType, sfType, reduced, contrast)
  ans <- datashield.aggregate(datasources, calltext)
  return(ans)
}