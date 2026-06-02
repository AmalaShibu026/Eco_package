Eco_meanD <- function(x, weights = NULL, center = mean, na.rm = FALSE) {
  
  # 1. The Core Math Machine 
  core_calc <- function(v) {
    if (na.rm) v <- na.omit(v)
    
    #find the center point using do.call
    if (is.function(center)) {
      if (is.null(weights)) {
        center_val <- center(v)
      } else {
        # This automatically passes both v and weights to your custom function
        center_val <- do.call(center, list(v, weights = weights))
      }
    } else {
      center_val <- center
    }
    
    # Calculate Deviation
    if (!is.null(weights)) {
      z <- .NormWeights(v, weights, na.rm = na.rm, zero.rm = TRUE)
      res <- sum(abs(z$x - center_val) * z$weights) / z$wsum
    } else {
      res <- mean(abs(v - center_val))
    }
    return(res)
  }
  
  # 2. The Data Router 
  if (is.data.frame(x)) {
    numeric_cols <- sapply(x, is.numeric)
    return(sapply(x[, numeric_cols, drop = FALSE], core_calc))
  }
  
  if (is.matrix(x)) {
    return(apply(x, MARGIN = 2, FUN = core_calc))
  }
  
  if (is.vector(x) || is.numeric(x)) {
    return(core_calc(x))
  }
  
  stop("Input must be a vector, matrix, or data frame.")
}