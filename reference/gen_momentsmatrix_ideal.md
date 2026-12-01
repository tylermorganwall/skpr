# Integrate model-column products on an unconstrained prediction region

The I search and design diagnostics use uniform continuous factors over
their ranges and equal mass per feasible combination of categorical
levels.

## Usage

``` r
gen_momentsmatrix_ideal(candidate_set, model, contrastslist)
```

## Arguments

- candidate_set:

  Normalized candidates defining the factors and their levels.

- model:

  Model formula for the search or evaluation.

- contrastslist:

  Named contrasts used to construct the run matrix.

## Value

Full region moments in model-matrix column order.
