eco_median <- function(x,
                       na.rm = FALSE,
                       exclude = NULL,
                       ...) {
  
  # Handle factor
  if (is.ordered(x)) {
    
    med_index <- median(unclass(x), na.rm = na.rm)
    
    return(levels(x)[med_index])
  }

  # Handle data frame
  if (is.data.frame(x)) {
    
    num_cols <- sapply(x, is.numeric)
    
    if (!is.null(exclude))
      x <- x[ , !(names(x) %in% exclude), drop = FALSE]
    
    return(sapply(x[sapply(x, is.numeric)],
                  eco_median,
                  na.rm = na.rm))
  }
  
  # Handle list
  if (is.list(x) && !is.data.frame(x))
    return(lapply(x, eco_median, na.rm = na.rm))
  
  # Handle array
  if (is.array(x))
    x <- as.vector(x)
  
  # Handle logical
  if (is.logical(x))
    return(as.logical(median(as.numeric(x), na.rm = na.rm)))
  
  # Numeric check
  if (!is.numeric(x))
    stop("need numeric data")
  
  # Remove names
  if (length(names(x)))
    names(x) <- NULL
  
  # NA handling
  if (na.rm)
    x <- x[!is.na(x)]
  else if (any(is.na(x)))
    return(x[NA_integer_])
  
  # Length check
  n <- length(x)
  
  if (n == 0L)
    return(x[NA_integer_])
  
  # Median calculation
  half <- (n + 1L) %/% 2L
  
  if (n %% 2L == 1L)
    sort(x, partial = half)[half]
  else
    mean(sort(x, partial = half + 0L:1L)[half + 0L:1L])
}