#' Calculate allocation matrices
#'
#' In the CL-PFU database, allocation matrices (**C**_Y and **C**_EIOU)
#' are used at the country level to calculate useful energy
#' in the final demand (**Y**) and energy industry own use (**U**_EIOU)
#' matrices for each individual country.
#' The countries are subsequently aggregated to regions.
#' Thus, regions do not have allocation matrices.
#' This function calculates allocation matrices
#' for any aggregated region from individual
#' country **Y**_fu_details, **U**_EIOU_fu_details, and
#' **eta**_i matrices.
#' As such, this function can calculate
#' **C**_Y and **C**_EIOU matrices
#' that did not formerly exist
#' for aggregated regions.
#' This function also works for countries where
#' allocation matrices are already known, which
#' provides a good way to test the algorithm
#' encoded in this function.
#'
#' The algorithm is as follows:
#'
#' 1. for each country in the aggregation,
#'    use the useful-stage details matrices
#'    and final-to-useful efficiencies to
#'    calculate the final energy associated with each
#'    useful energy carrier.
#' 2. Aggregate the final energy version of the
#'    details matrices.
#' 3. Calculate final-stage allocation fractions.
#'
#' The incoming data frame (`.df`)
#' must be a `matsindf` data frame and
#' is assumed to
#' contain the following columns:
#'
#' - metadata columns such as
#'     - Dataset,
#'     - ValidFromVersion,
#'     - ValidToVersion,
#'     - Country,
#'     - EnergyType,
#'     - LastStage,
#'     - Year,
#'     - etc.
#' - `Y_fu_details`: contains the useful energy associated with final demand.
#' - `U_eiou_fu_details`: contains the useful energy associates with energy industry own use.
#' - `eta_i`: contains final-to-useful machine efficiencies
#'
#' @param .df A `matsindf`, wide-by-matrices data frame containing the required columns.
#' @param Y_fu_details The name of a column in `.df` that contains
#'                     **Y**_fu_details matrix or the name of a column in `.sutmats`
#'                     that contains the same.
#'                     This is a "details" matrix that has
#'                     final energy carriers and sectors in rows (with arrow notation) and
#'                     fu machines and useful energy carriers in columns (with from notation).
#'                     The entries in the matrix are useful energy associated
#'                     with these flows.
#'                     Default is "`r Recca::psut_cols$Y_fu_details`".
#' @param U_eiou_fu_details The **U**_eiou_fu_details matrix or the name of a column in `.sutmats`
#'                          that contains the same.
#'                          This is a "details" matrix that has
#'                          final energy carriers and energy industry own use
#'                          machines in rows (with arrow notation) and
#'                          final-to-useful machines and useful energy carriers
#'                          in columns (with from notation).
#'                          Default is "`r Recca::psut_cols$U_eiou_fu_details`".
#' @param eta_i The **eta**_i vector or the name of a column in `.sutmats`
#'              that contains the same.
#'              This vector gives the energy efficiency of all final-to-useful machines.
#'              Rows should contain machine names and useful energy carriers
#'              (with arrow notation).
#'              Default is "`r Recca::efficiency_cols$eta_i`".
#' @param aggregate A boolean that tells whether to aggregate on the `country` column
#'                  prior to calculating allocation matrices.
#'                  Default is `TRUE`.
#'                  Setting `FALSE` calculates allocation matrices for each country
#'                  individually.
#' @param vectorized_notation The notation used internally when a matrix
#'                            is vectorized.
#'                            Default is `RCLabels::arrow_notation`.
#' @param details_col_notation The notation for the column names of the
#'                             details matrices.
#'                             Default is `RCLabels::from_notation`.
#' @param eta_i_rowtype The row type for the `eta_i` vector to be used internally.
#'                      Typically, the `eta_i` vector has a row type of "Product".
#'                      However, `U_eiou_fu_details` typically has
#'                      column type of "Industry -> Product",
#'                      which won't match when post-multiplying
#'                      `U_eiou_fu_details` by `eta_i_hat_inv` internally.
#'                      The default is "Industry -> Product" to enable matching
#'                      column and row types.
#' @param C_Y_colname The name of the output column that contains calculated
#'                    allocation matrices for final demand (**C**_Y).
#'                    Default is `Recca::alloc_cols$C_Y` or
#'                    "`r Recca::alloc_cols$C_Y`".
#' @param C_eiou_colname The name of the output column that contains calculated
#'                       allocation matrices for energy industry own use
#'                       (**C**_EIOU).
#'                       Default is `Recca::alloc_cols$C_eiou` or
#'                       "`r Recca::alloc_cols$C_eiou`".
#' @param country_colname The string name of the column in `.df` that contains country codes.
#' @param etai_hat_inv_colname The string name of an internally calculated column containing
#'                             diagonal matrices of inverted final-to-useful machine efficiencies.
#' @param Y_f_details The string name of an internally calculated column containing
#'                    final-stage versions of the useful-stage details matrix
#'                    (**Y**_fu_details).
#' @param U_EIOU_f_details The string name of an internally calculated column containing
#'                         final-stage versions of the useful-stage details matrix
#'                         (**U**_EIOU_fu_details).
#' @param matnames The string name of an internally generated column containing names of matrices.
#' @param matvals The string name of an internally generated column containing matrices.
#' @param C_Y_colname The string name of the output column containing calculated
#'                    final demand allocation matrices (**C**_Y).
#' @param C_eiou_colname The string name of the output column containing calculated
#'                       energy industry own use allocation matrices (**C**_EIOU).
#'
#' @returns A version of `.df` with pre-existing metadata and two new columns,
#'          `C_Y_colname` and `C_eiou_colname`.
#'
#' @export
#'
#' @examples
#' Yfudetails <- matrix(c(20, 34.5, 0,
#'                        0, 0, 0,
#'                        0, 0, 0,
#'                        0, 0, 22.5),
#'                      byrow = TRUE,
#'                      nrow = 4, ncol = 3,
#'                      dimnames = list(c("Ef1 -> S1", "Ef1 -> S2",
#'                                        "Ef2 -> S1", "Ef2 -> S2"),
#'                                      c("Eu1 [from M1]", "Eu2 [from M2]",
#'                                        "Eu3 [from M3]"))) |>
#'   matsbyname::setrowtype("Product -> Industry") |>
#'   matsbyname::setcoltype("Product [from Industry]")
#' etai_vec <- matrix(c(0.2,
#'                      0.3,
#'                      0.5),
#'                     dimnames = list(c("M1 -> Eu1",
#'                                       "M2 -> Eu2",
#'                                       "M3 -> Eu3"),
#'                                     "col")) |>
#'   matsbyname::setcoltype("Industry")
#' # For simplicity, assume that Y_EIOU_f is the same as Yf.
#' U_EIOU_fu_details <- Yfudetails
#'
#' tibble::tibble(Y_fu_details = list(Yfudetails),
#'                U_EIOU_fu_details = list(U_EIOU_fu_details),
#'                eta_i = list(etai_vec)) |>
#'   calc_C_Y_C_EIOU()
calc_C_Y_C_EIOU <- function(.df = NULL,
                            Y_fu_details = Recca::psut_cols$Y_fu_details,
                            U_eiou_fu_details = Recca::psut_cols$U_eiou_fu_details,
                            eta_i = Recca::efficiency_cols$eta_i,
                            aggregate = TRUE,
                            vectorized_notation = RCLabels::arrow_notation,
                            details_col_notation = RCLabels::from_notation,
                            eta_i_rowtype = "Industry -> Product",
                            country_colname = Recca::psut_cols$country,
                            # Internal column names
                            etai_hat_inv_colname = "etai_hat_inv",
                            Y_f_details = "Y_f_details",
                            U_EIOU_f_details = "U_EIOU_f_details",
                            matnames = "matnames",
                            matvals = "matvals",
                            # Output column names
                            C_Y_colname = Recca::alloc_cols$C_Y,
                            C_eiou_colname = Recca::alloc_cols$C_eiou) {

  f_details <- .df |>
    dplyr::mutate(
      "{etai_hat_inv_colname}" := .data[[eta_i]] |>
        # To get correct row and column types.
        matsbyname::setrowtype(eta_i_rowtype) |>
        matsbyname::hatinv_byname(keep = "rownames"),
      "{Y_f_details}" := .data[[Y_fu_details]] |>
        matsbyname::switch_notation_byname(margin = 2,
                                           from = list(details_col_notation),
                                           to = list(vectorized_notation),
                                           flip = TRUE) |>
        # multiply useful stage by inverted efficiencies to obtain final stage energy
        matsbyname::matrixproduct_byname(.data[[etai_hat_inv_colname]]) |>
        matsbyname::clean_byname(),

      "{U_EIOU_f_details}" := .data[[U_eiou_fu_details]] |>
        matsbyname::switch_notation_byname(margin = 2,
                                           from = list(details_col_notation),
                                           to = list(vectorized_notation),
                                           flip = TRUE) |>
        # multiply useful stage by inverted efficiencies to obtain final stage energy
        matsbyname::matrixproduct_byname(.data[[etai_hat_inv_colname]]) |>
        matsbyname::clean_byname(),
      # Remove the useful-stage details columns prior to pivoting.
      "{Y_fu_details}" := NULL,
      "{U_eiou_fu_details}" := NULL,
      # Remove the eta_i and eta_i_hat_inv columns prior to pivoting
      "{eta_i}" := NULL,
      "{etai_hat_inv_colname}" := NULL
    )
  if (aggregate) {
    f_details <- f_details |>
      # Pivot to get ready to aggregate
      tidyr::pivot_longer(cols = dplyr::all_of(c(Y_f_details, U_EIOU_f_details)),
                          names_to = matnames,
                          values_to = matvals) |>
      # Group on all columns except country and matvals
      # before summing all countries.
      matsindf::group_by_everything_except(c(country_colname, matvals)) |>
      dplyr::summarise(matvals = matsbyname::sum_byname(matvals, .summarise = TRUE),
                       .groups = "drop") |>
      # Pivot wider to separate the details matrices
      tidyr::pivot_wider(names_from = matnames, values_from = matvals)
  }
  f_details |>
    dplyr::mutate(
      # Calculate fractions of final energy, which are the allocations.
      "{C_Y_colname}" := matsbyname::fractionize_byname(Y_f_details, margin = 1),
      "{C_eiou_colname}" := matsbyname::fractionize_byname(U_EIOU_f_details, margin = 1),
      # Eliminate the unneeded final columns
      "{Y_f_details}" := NULL,
      "{U_EIOU_f_details}" := NULL
    )
}
