# Calculate the prediction-region moments for an I-optimal search

Builds the I-optimality moment matrix from the supplied prediction rows
or from numerical integration over the feasible region at each factor
level. All model-column products contribute, including categorical
interactions.

## Usage

``` r
gen_momentsmatrix_constrained(
  candidate_set,
  formula = ~.,
  n_samples_per_dimension = 10,
  user_provided_high_res_candidateset = FALSE,
  contrastslist = NULL
)
```

## Arguments

- candidate_set:

  Prediction points on the same numeric scale as the search.

- formula:

  Default `~.`. Model formula specifying the terms.

- n_samples_per_dimension:

  Default `10`. Number of samples to take per dimension when
  interpolating inside the convex hull.

- user_provided_high_res_candidateset:

  Default `FALSE`. Use equal weight per supplied row instead of
  interpolating the convex hull.

- contrastslist:

  Default `NULL`. Named factor contrasts from the search. The default
  uses simplex contrasts.

## Value

A square moment matrix in model-column order.
