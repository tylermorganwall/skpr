# Construct region moments in the coding used to score the design

Generation and evaluation share the same product-region integral, convex
hull approximation and explicit-grid average. The optimizer can request
its own column order when whole-plot terms precede subplot terms.

## Usage

``` r
get_moment_matrix(
  model,
  factors,
  contrastslist,
  candidate_set_normalized = NULL,
  moment_sample_density = 10,
  high_resolution_candidate_set = NA
)
```

## Arguments

- model:

  Model formula for the search or evaluation.

- factors:

  Column names of the model matrix used to calculate I.

- contrastslist:

  Factor contrasts used in that model matrix.

- candidate_set_normalized:

  Default `NULL`. Candidates on the search scale.

- moment_sample_density:

  Default `10`. Convex hull sampling density.

- high_resolution_candidate_set:

  Default `NA`. Prediction rows already expressed on the same scale and
  with the same factor levels as the run matrix.

## Value

Matrix of region moments, or NA if the prediction region is unknown.
