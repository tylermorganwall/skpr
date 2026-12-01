#' Construct region moments in the coding used to score the design
#'
#' Generation and evaluation share the same product-region integral, convex
#' hull approximation and explicit-grid average. The optimizer can request
#' its own column order when whole-plot terms precede subplot terms.
#' @param model Model formula for the search or evaluation.
#' @param factors Column names of the model matrix used to calculate I.
#' @param contrastslist Factor contrasts used in that model matrix.
#' @param candidate_set_normalized Default `NULL`. Candidates on the search scale.
#' @param moment_sample_density Default `10`. Convex hull sampling density.
#' @param high_resolution_candidate_set Default `NA`. Prediction rows already
#'   expressed on the same scale and with the same factor levels as the run matrix.
#' @return Matrix of region moments, or NA if the prediction region is unknown.
#' @keywords internal
get_moment_matrix = function(
  model,
  factors,
  contrastslist,
  candidate_set_normalized = NULL,
  moment_sample_density = 10,
  high_resolution_candidate_set = NA
) {
  variables = all.vars(model)
  contrastslist = contrastslist[intersect(names(contrastslist), variables)]
  if (!length(contrastslist)) {
    contrastslist = NULL
  }
  if (is.data.frame(high_resolution_candidate_set)) {
    mm = gen_momentsmatrix_constrained(
      high_resolution_candidate_set,
      model,
      user_provided_high_res_candidateset = TRUE,
      contrastslist = contrastslist
    )
  } else if (!is.data.frame(candidate_set_normalized)) {
    warning(
      "If a design was not generated in `skpr` (and thus does not have the 'candidate_set' attribute), ",
      "you must pass a candidate set to `high_resolution_candidate_set` to calculate I-optimality."
    )
    return(NA_real_)
  } else if (
    !any(vapply(candidate_set_normalized, is.numeric, logical(1))) ||
      !detect_disallowed_combinations(candidate_set_normalized)
  ) {
    mm = gen_momentsmatrix_ideal(candidate_set_normalized, model, contrastslist)
  } else {
    warning(
      "Generating a convex hull of the candidate set to generate a ",
      "dense sampling of the space for a numerical integration of I-optimality. ",
      "For a faster and more accurate calculation, generate the high resolution ",
      "candidate set yourself and pass it to `high_resolution_candidate_set`."
    )
    # Cache the actual coding, including contrast functions that capture parameters.
    for (name in names(contrastslist)) {
      f = as.factor(candidate_set_normalized[[name]])
      contrasts(f) = contrastslist[[name]]
      contrastslist[[name]] = contrasts(f)
    }
    key = digest::digest(list(
      attr(terms(model), "factors"),
      attr(terms(model), "intercept"),
      candidate_set_normalized,
      moment_sample_density,
      contrastslist
    ))
    mm = skpr_moment_matrix_cache[[key]]
    if (is.null(mm)) {
      mm = gen_momentsmatrix_constrained(
        candidate_set_normalized,
        model,
        n_samples_per_dimension = moment_sample_density,
        contrastslist = contrastslist
      )
      skpr_moment_matrix_cache[[key]] = mm
    }
  }
  return(mm[factors, factors, drop = FALSE])
}

#' Express prediction-region moments in the evaluated model's coding
#'
#' A saved I design can use different factor contrasts, factor levels or
#' numeric scales from its evaluation. Map its stored moments into the
#' evaluation basis using the two model matrices on the same runs.
#' @param design Original run table with any stored design attributes.
#' @param model Evaluation formula.
#' @param X Evaluation model matrix in run order.
#' @param contrastslist Factor contrasts used to build X.
#' @param moment_sample_density Convex hull sampling density.
#' @param grid Optional prediction data in original units, or NA.
#' @return Region moments in the column order and coding of X.
#' @keywords internal
#' @noRd
evaluation_moments = function(
  design,
  model,
  X,
  contrastslist,
  moment_sample_density,
  grid
) {
  model = terms(model, data = design)
  stored = attr(design, "moments.matrix")
  original = attr(design, "model_matrix")
  generating_model = attr(design, "generating_model")
  if (
    !is.data.frame(grid) &&
      is.matrix(stored) &&
      is.matrix(original) &&
      !is.null(generating_model) &&
      nrow(original) == nrow(X) &&
      setequal(
        attr(terms(generating_model), "term.labels"),
        attr(terms(model), "term.labels")
      ) &&
      attr(terms(generating_model), "intercept") ==
        attr(terms(model), "intercept")
  ) {
    change = qr.coef(qr(original), X)
    if (
      all(is.finite(change)) &&
        isTRUE(all.equal(as.vector(original %*% change), as.vector(X)))
    ) {
      return(crossprod(change, stored %*% change))
    }
  }

  candidates = attr(design, "candidate_set")
  fixed = attr(design, "covariates")
  if (!is.null(fixed)) {
    if (!is.data.frame(grid)) {
      grid = attr(design, "covariate_grid")
    }
    if (!is.data.frame(grid)) {
      grid = candidates
    }
    fixed_names = intersect(names(fixed), all.vars(model))
    if (!any(fixed_names %in% names(grid)) && length(fixed_names)) {
      grid = merge(fixed[fixed_names], grid, by = NULL)
    }
  }
  if (is.data.frame(grid)) {
    variables = intersect(all.vars(model), names(design))
    grid = normalize_prediction_points(grid[variables], design)
  } else if (is.data.frame(candidates)) {
    variables = intersect(all.vars(model), names(candidates))
    candidates = normalize_prediction_points(candidates[variables], design)
  }
  return(get_moment_matrix(
    model,
    colnames(X),
    contrastslist,
    candidates,
    moment_sample_density,
    grid
  ))
}
