# Convert one matrix from energy to exergy

A helper function for
[`extend_to_exergy()`](https://matthewheun.github.io/Recca/reference/extend_to_exergy.md)
and
[`extend_fu_details_to_exergy()`](https://matthewheun.github.io/Recca/reference/extend_fu_details_to_exergy.md)
that is beneficial in other circumstances, too.

## Usage

``` r
extend_one_matrix_to_exergy(
  .df = NULL,
  m,
  phi_vec,
  product_margin,
  m_piece = "all",
  phi_piece = "all",
  notation = RCLabels::bracket_notation,
  prepositions = RCLabels::prepositions_list,
  out_colname = "m_exergy"
)
```

## Arguments

- .df:

  An optional `matsindf` data frame.

- m:

  An energy matrix to be converted to exergy or the name of a column in
  `.df` with the same.

- phi_vec:

  A vector of exergy-to-energy ratios (phi) or the name of a column in
  `.df` with the same.

- product_margin:

  An integer of length `1`, the margin of `m` containing products, `1`
  means rows, `2` means columns.

- m_piece:

  A character vector of length `1`, the piece of row and column names of
  `m` against which row names of the `phi` vector is to be matched.
  Default is "all", meaning that entire names are to be matched.

- phi_piece:

  A character vector of length `1`, the piece of row names in the `phi`
  vector against which row and column names for `m` is to be matched.
  Default is "all", meaning that entire names are to be matched.

- notation:

  The nomenclature for the row and column labels. Default is
  [`RCLabels::bracket_notation`](https://matthewheun.github.io/RCLabels/reference/bracket_notation.html).

- prepositions:

  The prepositions to be used row and column notation. Default is
  [`RCLabels::prepositions_list`](https://matthewheun.github.io/RCLabels/reference/prepositions_list.html).

- out_colname:

  The name of the output column to be added to the right of `.df`.
  Default is "m_exergy".

## Value

A matrix with same size as `m` but converted from energy to exergy or
when `.df` is not `NULL`, `.df` with a column of matrices appended at
the right.

## Examples

``` r
sutmats <- UKEnergy2000mats |>
  # Put in wide-by-matrix format.
  tidyr::spread(key = matrix.name, value = matrix) |>
  # Eliminate services ECCs.
  dplyr::filter(LastStage %in% c("Final", "Useful")) |>
  dplyr::mutate(
    phi = RCLabels::make_list(Recca::phi_vec, n = dplyr::n(), lenx = 1)
  )
res <- sutmats |>
  extend_one_matrix_to_exergy(m = "R",
                              phi_vec = "phi",
                              product_margin = 2)
colnames(res)
#>  [1] "Country"    "Year"       "EnergyType" "LastStage"  "R"         
#>  [6] "S_units"    "U"          "U_EIOU"     "U_feed"     "V"         
#> [11] "Y"          "r_EIOU"     "phi"        "m_exergy"  
```
