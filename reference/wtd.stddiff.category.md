# Weighted/unweighted ASD for categorical variables

Weighted/unweighted ASD for categorical variables

## Usage

``` r
wtd.stddiff.category(
  data,
  gcol,
  vcol,
  use_weights = FALSE,
  group_names = c("CONTROL", "EXPOSED")
)
```

## Arguments

- data:

  input data frame, containing a group column (gcol),variable column
  (vcol) and weights column (use_weights)

- gcol:

  index of the group column

- vcol:

  index of the variable column for which the ASD is to be computed

- use_weights:

  FALSE for unweighted ASD, otherwise name of the column in data
  containing the weights

- group_names:

  levels of the group variable of interest for output display. Defaults
  to CONTROL and EXPOSED

## Details

This function is based on the unstandardized differences in the
`stddiff` package, but uses the weighted table from `Hmisc::`
