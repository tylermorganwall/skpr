#'@title Prior levels
#'
#'@description Returns number of levels prior to each parameter
#'
#'@keywords internal
#'@return Returns a vector consisting of the number
#'of levels preceeding each parameter (including the intercept)
priorlevels = function(levelvector) {
  sum = 0
  priors = c(0)
  for (x in seq_along(levelvector)) {
    sum = sum + levelvector[x]
    priors = c(priors, sum)
  }
  return(priors)
}
