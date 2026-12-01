#' Integrate model-column products on an unconstrained prediction region
#'
#' The I search and design diagnostics use uniform continuous factors over their ranges
#' and equal mass per feasible combination of categorical levels.
#' @param candidate_set Normalized candidates defining the factors and their levels.
#' @param model Model formula for the search or evaluation.
#' @param contrastslist Named contrasts used to construct the run matrix.
#' @return Full region moments in model-matrix column order.
#' @keywords internal
gen_momentsmatrix_ideal = function(candidate_set, model, contrastslist) {
  continuous = names(candidate_set)[vapply(candidate_set, is.numeric, logical(1))]
  categorical = setdiff(names(candidate_set), continuous)
  # At x = 1 every monomial equals one, leaving just its categorical multiplier.
  rows = if (length(categorical)) !duplicated(candidate_set[categorical]) else 1L
  profiles = candidate_set[rows, , drop = FALSE]
  for (name in continuous) profiles[[name]] = 1
  model = terms(model, data = candidate_set)
  X = model.matrix(model, profiles, contrasts.arg = contrastslist)
  moment = crossprod(X) / nrow(X)

  # Integrate each continuous power over its interval. On [-1, 1], the
  # moment is zero for odd powers and 1/(k+1) for even powers.
  # Use term assignments so every contrast column of an interaction gets the
  # same continuous powers, including models without an intercept.
  variables = as.list(attr(model, "variables"))[-1L]
  incidence = attr(model, "factors") > 0
  for (name in continuous) {
    powers = numeric(length(variables))
    for (i in seq_along(variables)) {
      expr = variables[[i]]
      if (!(name %in% all.vars(expr))) next
      if (identical(expr, as.name(name))) {
        powers[i] = 1
      } else if (is.call(expr) && identical(expr[[1L]], quote(I)) &&
                 is.call(expr[[2L]]) && identical(expr[[2L]][[1L]], quote(`^`)) &&
                 identical(expr[[2L]][[2L]], as.name(name))) {
        power = expr[[2L]][[3L]]
        if (!is.numeric(power) || length(power) != 1L || !is.finite(power) ||
            power < 0 || power != floor(power)) {
          stop("Supply a high_resolution_candidate_set for non-polynomial terms.")
        }
        powers[i] = power
      } else {
        stop("Supply a high_resolution_candidate_set for non-polynomial terms.")
      }
    }
    degree = c(0, as.vector(powers %*% incidence))[1L + attr(X, "assign")]
    exponent = outer(degree, degree, "+")
    limits = range(candidate_set[[name]])
    k = exponent + 1
    moment = moment * ((limits[2L]^k - limits[1L]^k) / (diff(limits) * k))
  }
  return(moment)
}
