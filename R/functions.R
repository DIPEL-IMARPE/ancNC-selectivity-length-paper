weighing <- function(vector, marks, ab = list(a, b), wgt){
  
  vector = as.vector(t(vector))
  vec = sum(vector)
  
  if(vec > 0 & wgt > 0){
    weight =   ab$a*(marks^ab$b)
    weight = sum(vector*weight)
    fx = wgt/weight
  }else{
    fx = NA
  }
  
  return(fx)
}

VectorInVector = function(pattern, tag)
{
  lenTag = length(pattern) - 1
  result = NULL
  for(i in seq(length(tag) - lenTag))
  {
    if(isTRUE(identical(tag[seq(i, i + lenTag)], pattern)))
      result = c(result, i)
  }
  return(result)
}

cleanZeros = function(vect, nzeros = 1)
{
  data = matrix(vect)
  data[data == 0] = NA
  
  if((sum(is.na(data)) == length(data)) | (sum(!is.na(data)) == length(data)))
    return(data)
  
  if(nzeros > 0)
  {
    iniIndex = apply(matrix(apply(data, 1, is.na)), 2, VectorInVector, pattern = c(TRUE, FALSE))
    finIndex = apply(matrix(apply(data, 1, is.na)), 2, VectorInVector, pattern = c(FALSE, TRUE))
    
    index.fill = which(!is.na(data))
    index = NULL
    for(k in seq_len(length(iniIndex)))
      index = c(index, seq(iniIndex[k] - nzeros + 1, iniIndex[k]))
    for(k in seq_len(length(finIndex)))
      index = c(index, seq(finIndex[k] + 1, finIndex[k] + nzeros))
    index = index[!index %in% index.fill]
    
    data[index] = 0
  }
  return(data)
}


logistic <- function(size, L50, slope) {
  1 / (1 + exp(-slope * (size - L50)))
}


dome <- function(size, Lopt, sigma) {
  exp(-((size - Lopt)^2) / (2 * sigma^2))
}

knife_edge <- function(size, L50) {
  ifelse(size >= L50, 1, 0)
}

double_logistic <- function(size, L50up, slope_up, 
                            L50down, slope_down) {
  up <- 1 / (1 + exp(-slope_up * (size - L50up)))
  down <- 1 / (1 + exp(slope_down * (size - L50down)))
  up * down
}

opt_bpts <- function(x) {
  #x = bpts_sum$RSS["BIC",]
  n <- length(x)
  lowest <- vector("logical", length = n-1)
  lowest[1] <- FALSE
  for (i in 2:n) {
    lowest[i] <- x[i] < x[i-1] & x[i] < x[i+1]
  }
  out <- as.integer(names(x)[lowest])
  return(out)
}

fun.axis <- function(iniTime = iniTime, finTime = finTime){
  axis(1, at = seq(iniTime, finTime, 1), labels = F, tcl = -0.2)
  axis(1, at = seq(iniTime, finTime, 5), labels = T, tcl = -0.4, cex.axis = 1.00, las = 2)
  axis(2, at = seq(0, 1.5, 0.1), labels = F, tcl = -0.2)
  axis(2, at = seq(0, 1.5, 0.2), labels = T, tcl = -0.4, cex.axis = 1.00)
  return(invisible())
}
