#' Find Common Experiments Across Servers; client-side
#'
#' Given a MultiAssayExperiment object for a set of servers, the function extracts common experiments.
#' The function returns a list containing two data frames:
#'  - Pair_CommonExperiments, i.e. a data frame showing the number of common experiments for 
#'    each pair of servers;
#'  - Experiments_frequency, i.e. a data frame showing the frequency of each experiment.
#' 
#' @param MultiAssay A MultiAssayExperiment object;
#' @param datasources A list of DataSHIELD connections.  
#' 
#' @return A list of two data frames.
#' @export
#' 
ds.expIntersection <- function(MultiAssay){
  
  exp <- dsMultiAssayClient::ds.experiments(MultiAssay)
  
  if (length(names(exp))==1) {
    stop(paste0('Error: only one given input. Please enter another MultiAssayExperiment'))
  }
  
  comb <- combn(names(exp), 2, simplify = F) #create all possible combinations of server
  combdf<-sapply(comb, function(x) paste(x, collapse = ',')) #collapse the two server names into a single string

  extractexp<-lapply(comb, function(x) { #extracts experiments corresponding to combinations of servers
    sublists <- exp[x]
    lapply(sublists, function(x) names(x)) #output is a list of list
  })
  
  commonexp<-lapply(extractexp, function(x) x[[1]][x[[1]] %in% x[[2]]]) #extract names in common
  commonexp<-sapply(commonexp, function(x) paste(x, collapse = ', ')) #collapse exp names into a single string
  
  df <- data.frame(Servers=combdf, CommonExperiments=commonexp, stringsAsFactors = F)
  df[df==''] <- NA

  namesExp <- unlist(sapply(exp, function(x) names(x)), use.names = F)
  nExp <- length(exp) #number of experiments
  dfFreq <- as.data.frame(table(namesExp)/nExp) #count each name in vector namesExp and divides by the n of experiments
    
  return(list(Pair_CommonExperiments=df, Experiments_frequency=dfFreq))
  }
  
