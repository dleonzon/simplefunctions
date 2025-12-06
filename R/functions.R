# square numbers
square <- function(x) {
  if (!is.numeric(x)) stop("x must be numeric")
  x * x
}

# safe mean
mean_safe <- function(x) {
  if (!is.numeric(x)) stop("x must be numeric")
  mean(x, na.rm = TRUE)
}

# distance
distance <- function(a, b) {
  if (!is.numeric(a) || !is.numeric(b))
    stop("Inputs must be numeric")

  if (length(a) != length(b))
    stop("Vectors must be the same length")

  sqrt(sum((a - b)^2))
}

# S3 class
new_math <- function(values) {
  if (!is.numeric(values)) stop("values must be numeric")

  structure(
    list(values = values),
    class = "mathvec"
  )
}

print.mathvec <- function(x) {
  cat("mathvec object with", length(x$values), "values:\n")
  print(x$values)
}
