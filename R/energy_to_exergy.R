#' Extend an ECC in PSUT format from energy to exergy
#'
#' A conversion chain can be represented in energy or mass terms (conserved quantities)
#' or in exergy terms (a non-conserved quantity).
#' This function moves from an energy or mass quantification to an exergy quantification,
#' given the matrices for the mass/energy quantification and
#' `phi` (exergy-to-energy ratio) vectors.
#' Optionally, this function calculates and endogenizes
#' losses of the conserved quantity and
#' irreversibility (exergy destruction)
#' using the arguments `losses_alloc`, `losses_sector`,
#' `irrev_alloc`, and `irrev_sector`.
#'
#' Internally, this function uses `matsindf::apply()`, so
#' the PSUT matrices can be provided
#' as individual matrices,
#' in a named list (passed in `.sutmats`), or
#' or in a data frame (also passed to `.sutmats`),
#' in which case the arguments should
#' give the string names in the list or
#' of columns in the `.sutmats` data frame.
#' The default is strings for most arguments,
#' thereby assuming `.sutmats` will be supplied
#' with a list or data frame.
#'
#' The vector `phi` is considered to be a store of values
#' to be applied to each type of energy carrier.
#' To determine which entry in the `phi` vector
#' is matched against which energy carrier,
#' `mat_piece` and `phi_piece` are consulted.
#' `mat_piece` and `phi_piece` can be any of
#' "all", "pref", "suff", "noun", or
#' one of many prepositions.
#' Consult the `RCLabels` package for details.
#'
#' The input should be a conversion chain
#' that contains conserved quantities (probably mass or energy).
#' Optionally, the conversion chain may already
#' have endogenized transformation losses (wastes).
#' The output contains a new version of the conversion chain
#' in exergy terms with (optionally)
#' all transformation losses endogenized and
#' exergy destruction (irreversibility) calculated.
#'
#' Between input and output, the following steps are taken:
#'
#' 1. Optionally, if `endogenize_losses_irrev` is `TRUE`,
#'    transformation losses of the conserved quantity
#'    are calculated and endogenized into the **V** and **Y** matrices
#'    via a call to [Recca::endogenize_losses()].
#'    If `intra_industry_balance` is `NULL`,
#'    losses of the conserved quantity are calculated
#'    within [Recca::endogenize_losses()]
#'    via a call to [Recca::calc_intra_industry_balance()].
#'    If the input already has endogenized losses,
#'    there will be no change to the incoming conversion chain.
#'    Set `clean_mats` to `TRUE` to eliminate new `0` balance columns.
#'    The `losses_alloc` and `losses_sector` arguments are passed
#'    to [Recca::endogenize_losses()].
#' 2. All matrices of the conversion chain are extended to exergy
#'    by pre- or post-multiplying the diagonalized `phi` vector
#'    into the PSUT matrices.
#'    Transformation losses calculated previously (in Step 1.)
#'    become exergy losses,
#'    i.e., the exergy of transformation losses.
#' 3. Optionally, if `endogenize_losses_irrev` is `TRUE`,
#'    transformation losses of the (non-conserved) exergy flows are
#'    endogenized into the **V** and **Y** matrices
#'    via another call to [Recca::endogenize_losses()].
#'    These transformation losses are interpreted as
#'    exergy destruction (irreversibility).
#'    The `irrev_alloc` and `irrev_sector` arguments are passed
#'    to [Recca::endogenize_losses()].
#'
#' Throughout the function,
#' inter-industry balances are verified via
#' [Recca::verify_inter_industry_balance()].
#' After Step 1.,
#' across-industry balances are verified via
#' [Recca::verify_intra_industry_balance()].
#'
#' The new version of the conversion chain is contained in named arguments
#' (or columns if `.sutmats` is a data frame) named with the suffix
#' `.exergy_suffix`, by default "_exergy".
#' If `.sutmats` is a data frame,
#' a tidy data frame can be output with an `energy_type` column
#' by setting `clean_up_df = TRUE` (the default).
#' The `energy_type` column is filled with
#' `exergy`, by default
#' [Recca::energy_types]`$x` or "`r Recca::energy_types$x`".
#'
#' @param .sutmats An optional data frame of mass or energy
#'                 (conserved quantities)
#'                 conversion chains in wide-by-matrix format.
#' @param clean_up_df When `.sutmats` is a data frame,
#'                    tells whether to [tidyr::pivot_longer()] the result,
#'                    remove no-longer-needed input columns
#'                    `phi`, `losses_alloc`, and `irrev_alloc`, and
#'                    fill the `energy_type` column with
#'                    the value of the `exergy` argument
#'                    for the exergy versions of the ECC matrices.
#'                    Default is `TRUE`.
#' @param endogenize_losses_irrev A boolean that tells whether to endogenize
#'                                losses of the conserved quantity and
#'                                calculate irreversibility
#'                                (exergy destruction) of the industries
#'                                in the exergy version of the
#'                                conversion chain.
#'                                Default is `FALSE`.
#' @param R Resources (**R**) matrix or name of the column in `.sutmats`
#'          that contains same.
#'          Default is [Recca::psut_cols]`$R` or
#'          "`r Recca::psut_cols$R`".
#' @param U Use (**U**) matrix or name of the column in `.sutmats`
#'          that contains same.
#'          Necessary for verifying calculating losses.
#'          Default is [Recca::psut_cols]`$U` or
#'          "`r Recca::psut_cols$U`".
#' @param V Make (**V**) matrix or name of the column in `.sutmats`
#'          that contains same.
#'          Default is [Recca::psut_cols]`$V` or
#'          "`r Recca::psut_cols$V`".
#' @param Y Final demand (**Y**) matrix or name
#'          of the column in `.sutmats` that contains same.
#'          Default is [Recca::psut_cols]`$Y` or
#'          "`r Recca::psut_cols$Y`".
#' @param U_feed Feedstock use (**U_feed**) matrix or name of the column in `.sutmats`
#'               that contains same.
#'               Default is [Recca::psut_cols]`$U_feed` or
#'               "`r Recca::psut_cols$U_feed`".
#' @param U_eiou Energy industry own use (**U_EIOU**) matrix or name of the column in `.sutmats`
#'               that contains same.
#'               Default is [Recca::psut_cols]`$U_eiou` or
#'               "`r Recca::psut_cols$U_eiou`".
#' @param r_eiou A matrix of the ratio of energy industry own use
#'               to total use for the use (**U**) matrix
#'               or name of the column in `.sutmats` that contains same.
#'               Default is [Recca::psut_cols]`$r_eiou` or
#'               "`r Recca::psut_cols$r_eiou`".
#' @param intra_industry_balance A vector or the name of the column containing
#'                               intra-industry balance vectors for the conserved quantity.
#'                               If missing, losses are calculated internally
#'                               with [calc_intra_industry_balance()]
#'                               before endogenizing.
#'                               Required only if `endogenize_losses_irrev` is `TRUE`.
#'                               Default is
#'                               [Recca::balance_cols]`$intra_industry_balance_colname` or
#'                               "`r Recca::balance_cols$intra_industry_balance_colname`".
#' @param losses_alloc A matrix or the name of the column containing
#'                     loss allocation matrices.
#'                     See details for structure of this matrix.
#'                     Required only if `endogenize_losses_irrev` is `TRUE`.
#'                     Default is [Recca::balance_cols]`$losses_alloc_colname` or
#'                     "`r Recca::balance_cols$losses_alloc_colname`".
#' @param losses_sector The string name of the sector
#'                      that will absorb losses in the **Y** matrix for the conserved quantity.
#'                      Required only if `endogenize_losses_irrev` is `TRUE`.
#'                      Default is [Recca::balance_cols]`$losses_sector`
#'                      or "`r Recca::balance_cols$losses_sector`".
#' @param phi A vector of exergy-to-energy ratios (phi)
#'            or the string name of a column in `.sutmats` containing same.
#'            Default is [Recca::psut_cols]`$phi` or
#'            "`r Recca::psut_cols$phi`".
#' @param irrev_alloc An irreversibility allocation matrix or the name of a column in
#'                    `.sutmats` containing same.
#'                    Required only if `endogenize_losses_irrev` is `TRUE`.
#'                    Default is [Recca::balance_cols]`$irrev_alloc_colname` or
#'                    "`r Recca::balance_cols$irrev_alloc_colname`".
#' @param irrev_sector The string name of the sector that will absorb irreversibilities
#'                     (exergy destruction)
#'                     in the **Y** matrix.
#'                     Required only if `endogenize_losses_irrev` is `TRUE`.
#'                     Default is [Recca::balance_cols]`$irrev_sector`
#'                     or "`r Recca::balance_cols$irrev_sector`".
#' @param clean_mats A boolean that tells whether the outgoing
#'                   **V** and **Y** matrices with endogenized losses and
#'                   irreversibilities should have
#'                   `0` rows and columns removed.
#'                   Affects results only when `endogenize_irrev_losses` is `TRUE`.
#'                   Default is `FALSE`.
#' @param .exergy_suffix The string suffix to be appended to exergy versions of ECC matrices.
#' @param mat_piece The piece of row and column names for matrices
#'                  `R`, `U`, `V`, `Y`, `U_feed`, and `U_EIOU`
#'                  against which row names of the `phi` vector is to be matched.
#'                  Default is "all", meaning that entire names are to be matched.
#' @param phi_piece The piece of row names in the `phi` vector against which
#'                  row and column names for matrices
#'                  `R`, `U`, `V`, `Y`, `U_feed`, and `U_EIOU`
#'                  is to be matched.
#'                  Default is "all", meaning that entire names are to be matched.
#' @param notation The nomenclature for the row and column labels.
#'                 Default is `RCLabels::bracket_notation`.
#' @param prepositions The prepositions to be used row and column notation.
#'                     Default is `RCLabels::prepositions_list`.
#' @param R_exergy,U_exergy,U_feed_exergy,U_eiou_exergy,r_eiou_exergy,V_exergy,Y_exergy,energy_type
#'                  Names of output matrices.
#'                  Defaults are matrix names with `.exergy_suffix` appended.
#' @param exergy A string flow type to be given for the results.
#'               See [Recca::energy_types].
#'               Default is [Recca::energy_types]`$x` or
#'               "`r Recca::energy_types$x`".
#' @param tol The maximum allowable difference from `1` for the rowsums of
#'            loss allocation matrices.
#'            Also the maximum allowable different from `0` for the
#'            inter-industry balances and intra-industry balances.
#'            Default is `1e-6`.
#'
#' @return A data frame or list of matrices that represents the exergy version of the ECC.
#'
#' @export
#'
#' @examples
#' sutmats <- UKEnergy2000mats |>
#'   # Put in wide-by-matrix format.
#'   tidyr::pivot_wider(names_from = matrix.name,
#'                      values_from = matrix) |>
#'   # Eliminate services ECCs.
#'   dplyr::filter(LastStage %in% c("Final", "Useful"))
#' # Do not calculate losses or irreversibilities (exergy destruction)
#' sutmats |>
#'   dplyr::mutate(
#'     phi = RCLabels::make_list(Recca::phi_vec, n = dplyr::n(), lenx = 1)
#'   ) |>
#'   extend_to_exergy()
#' # Repeat, this time calculating losses and irreversibilities
#' # Create the losses allocation matrix
#' losses_alloc_mat <- matrix(1,
#'   dimnames = list("All industries",
#'                   "MTH.200.C -> Transformation losses")) |>
#'   matsbyname::setrowtype("Industry") |>
#'   matsbyname::setcoltype("Product")
#' losses_alloc_mat
#' # Create a phi vector
#' phi_vec <- matrix(c(1.06, 1.04,    # Crude, NG
#'                     1.06, 1, 1.06, # Diesel, Elect, Petrol
#'                     1,             # MD
#'                     0.143616257,   # LTH (assumed 50 C)
#'                     0.956,         # Light
#'                     0.36986157),   # MTH.200.C
#'                   dimnames = list(c("Crude", "NG",
#'                                     "Diesel", "Elect", "Petrol",
#'                                     "MD",
#'                                     "LTH",
#'                                     "Light",
#'                                     "MTH.200.C"),
#'                                   "phi")) |>
#'   matsbyname::setrowtype("Product") |>
#'   matsbyname::setcoltype("phi")
#' phi_vec
#' sutmats |>
#'   dplyr::mutate(
#'     "{Recca::balance_cols$losses_alloc_colname}" :=
#'       RCLabels::make_list(x = losses_alloc_mat, n = 2,lenx = 1),
#'     "{Recca::psut_cols$phi}" :=
#'       RCLabels::make_list(x = phi_vec, n = 2, lenx = 1),
#'     "{Recca::balance_cols$irrev_alloc_colname}" :=
#'       RCLabels::make_list(x = Recca::balance_cols$default_destruction_alloc_mat,
#'                           n = 2, lenx = 1)) |>
#'   extend_to_exergy(endogenize_losses_irrev = TRUE,
#'                    clean_mats = TRUE,
#'                    mat_piece = "noun",
#'                    notation = list(RCLabels::from_notation,
#'                                    RCLabels::arrow_notation))
extend_to_exergy <- function(.sutmats = NULL,
                             clean_up_df = TRUE,
                             endogenize_losses_irrev = FALSE,
                             # Input matrices
                             R = Recca::psut_cols$R,
                             U = Recca::psut_cols$U,
                             V = Recca::psut_cols$V,
                             Y = Recca::psut_cols$Y,
                             U_feed = Recca::psut_cols$U_feed,
                             U_eiou = Recca::psut_cols$U_eiou,
                             r_eiou = Recca::psut_cols$r_eiou,
                             losses_alloc = Recca::balance_cols$losses_alloc_colname,
                             losses_sector = Recca::balance_cols$losses_sector,
                             # Input vectors
                             intra_industry_balance = Recca::balance_cols$intra_industry_balance_colname,
                             phi = Recca::psut_cols$phi,
                             irrev_alloc = Recca::balance_cols$irrev_alloc_colname,
                             irrev_sector = Recca::balance_cols$irrev_sector,
                             clean_mats = FALSE,
                             mat_piece = "all",
                             phi_piece = "all",
                             notation = RCLabels::bracket_notation,
                             prepositions = RCLabels::prepositions_list,
                             energy_type = Recca::psut_cols$energy_type,
                             exergy = Recca::energy_types$x,
                             tol = 1e-6,
                             # Output names
                             .exergy_suffix = "_exergy",
                             R_exergy = paste0(Recca::psut_cols$R, .exergy_suffix),
                             U_exergy = paste0(Recca::psut_cols$U, .exergy_suffix),
                             V_exergy = paste0(Recca::psut_cols$V, .exergy_suffix),
                             Y_exergy = paste0(Recca::psut_cols$Y, .exergy_suffix),
                             U_feed_exergy = paste0(Recca::psut_cols$U_feed, .exergy_suffix),
                             U_eiou_exergy = paste0(Recca::psut_cols$U_eiou, .exergy_suffix),
                             r_eiou_exergy = paste0(Recca::psut_cols$r_eiou, .exergy_suffix)) {

  extend_func <- function(R_mat, U_mat, U_feed_mat, U_eiou_mat = NULL, V_mat, Y_mat, phi_vec,
                          intra_industry_balance_vec = NULL,
                          losses_alloc_mat = NULL,
                          irrev_alloc_mat = NULL) {

    if (is.null(U_eiou_mat)) {
      # There are some country, year combinations that do not
      # have any reported energy industry own use (EIOU).
      # So U_eiou_mat may be missing.
      # This should only happen when U_mat and U_feed are equal.
      # Verify this first.
      assertthat::assert_that(matsbyname::equal_byname(U_mat, U_feed_mat))
      # Create a usable U_eiou_mat by multiplying U_mat by 0.
      U_eiou_mat <- matsbyname::hadamardproduct_byname(U_mat, 0)
    }

    # When we get here, we should have single matrices

    # Verify that everything is balanced between industries
    # before performing any calculations
    verify_inter_industry_balance(
      R = R_mat, U = U_mat, V = V_mat, Y = Y_mat,
      balances = Recca::balance_cols$inter_industry_balance_colname,
      balanced = Recca::balance_cols$inter_industry_balanced_colname,
      error_on_imbalance = TRUE,
      tol = tol)

    if (endogenize_losses_irrev) {

      # Endogenize losses of the incoming conserved quantities
      # using the intra_industry_balance (if it exists)
      # or calculating it (if it does not).
      # Calculate losses of the conserved quantity
      V_losses <- "V_losses"
      Y_losses <- "Y_losses"
      heat_losses <- Recca::endogenize_losses(R = R_mat, U = U_mat, V = V_mat, Y = Y_mat,
                                              losses_alloc = losses_alloc_mat,
                                              losses_sector = losses_sector,
                                              clean = clean_mats,
                                              tol = tol,
                                              intra_industry_balance = intra_industry_balance_vec,
                                              V_prime = V_losses,
                                              Y_prime = Y_losses)
      V_losses_mat <- heat_losses[[V_losses]]
      Y_losses_mat <- heat_losses[[Y_losses]]
      if (clean_mats) {
        V_losses_mat <- matsbyname::clean_byname(V_losses_mat)
        Y_losses_mat <- matsbyname::clean_byname(Y_losses_mat)
      }
      # Verify that inter-industry balances are preserved
      Recca::verify_inter_industry_balance(R = R_mat, U = U_mat,
                                           V = V_losses_mat, Y = Y_losses_mat,
                                           tol = tol,
                                           error_on_imbalance = TRUE)
      # Verify that intra-industry balance is now observed
      Recca::verify_intra_industry_balance(U = U_mat, V = V_losses_mat,
                                           tol = tol,
                                           error_on_imbalance = TRUE)
      # Everything is OK. Reassign V_mat and Y_mat
      # to the versions with losses endogenized
      # for further calculations
      V_mat <- V_losses_mat
      Y_mat <- Y_losses_mat
    }

    # R_X = R_E * phi_hat
    R_X_mat <- extend_one_matrix_to_exergy(m = R_mat, phi_vec = phi_vec,
                                           product_margin = 2,
                                           m_piece = mat_piece,
                                           phi_piece = phi_piece,
                                           notation = notation,
                                           prepositions = prepositions) |>
      purrr::pluck(1)

    # U_X = phi_hat * U_E
    U_X_mat <- extend_one_matrix_to_exergy(m = U_mat,
                                           phi_vec = phi_vec,
                                           product_margin = 1,
                                           m_piece = mat_piece,
                                           phi_piece = phi_piece,
                                           notation = notation,
                                           prepositions = prepositions) |>
      purrr::pluck(1)

    # U_feed_X = phi_hat * U_feed_E
    U_feed_X_mat <- extend_one_matrix_to_exergy(m = U_feed_mat,
                                                phi_vec = phi_vec,
                                                product_margin = 1,
                                                m_piece = mat_piece,
                                                phi_piece = phi_piece,
                                                notation = notation,
                                                prepositions = prepositions) |>
      purrr::pluck(1)

    if (matsbyname::iszero_byname(U_eiou_mat)) {
      # Some countries have no EIOU, so we get a zero matrix here
      # that may or may not have energy carriers that are present
      # in phi_vec.
      # In this case, we should simply return the existing U_eiou_mat,
      # as the exergy version will be the same as the
      # energy version, all zeroes.
      U_eiou_X_mat <- U_eiou_mat
    } else {
      # U_eiou_X = phi_hat * U_eiou_E
      U_eiou_X_mat <- extend_one_matrix_to_exergy(m = U_eiou_mat,
                                                  phi_vec = phi_vec,
                                                  product_margin = 1,
                                                  m_piece = mat_piece,
                                                  phi_piece = phi_piece,
                                                  notation = notation,
                                                  prepositions = prepositions) |>
        purrr::pluck(1)
    }

    # V_X = V_E * phi_hat
    V_X_mat <- extend_one_matrix_to_exergy(m = V_mat,
                                           phi_vec = phi_vec,
                                           product_margin = 2,
                                           m_piece = mat_piece,
                                           phi_piece = phi_piece,
                                           notation = notation,
                                           prepositions = prepositions) |>
      purrr::pluck(1)

    # Y_X = phi_hat * Y_E
    Y_X_mat <- extend_one_matrix_to_exergy(m = Y_mat,
                                           phi_vec = phi_vec,
                                           product_margin = 1,
                                           m_piece = mat_piece,
                                           phi_piece = phi_piece,
                                           notation = notation,
                                           prepositions = prepositions) |>
      purrr::pluck(1)

    # r_eiou_X = U_eiou_X / U_eiou_X
    r_eiou_X_mat <- matsbyname::quotient_byname(U_eiou_X_mat, U_X_mat) %>%
      matsbyname::replaceNaN_byname()

    if (endogenize_losses_irrev) {

      # Calculate exergy losses, which are now exergy destruction (irreversibility)
      V_destruction <- "V_destruction"
      Y_destruction <- "Y_destruction"
      irreversibility <- Recca::endogenize_losses(R = R_X_mat,
                                                  U = U_X_mat,
                                                  V = V_X_mat,
                                                  Y = Y_X_mat,
                                                  losses_alloc = irrev_alloc_mat,
                                                  losses_sector = irrev_sector,
                                                  clean = clean_mats,
                                                  tol = tol,
                                                  V_prime = V_destruction,
                                                  Y_prime = Y_destruction)
      V_X_mat <- irreversibility[[V_destruction]]
      Y_X_mat <- irreversibility[[Y_destruction]]
      if (clean_mats) {
        V_X_mat <- matsbyname::clean_byname(V_X_mat)
        Y_X_mat <- matsbyname::clean_byname(Y_X_mat)
      }
    }

    # Verify that inter-industry balances remain
    Recca::verify_inter_industry_balance(R = R_X_mat, U = U_X_mat,
                                         V = V_X_mat, Y = Y_X_mat,
                                         tol = tol,
                                         error_on_imbalance = TRUE)

    # Create the list of items to return
    list(R_X_mat,
         U_X_mat,
         U_feed_X_mat,
         U_eiou_X_mat,
         V_X_mat,
         Y_X_mat,
         r_eiou_X_mat) %>%
      magrittr::set_names(c(R_exergy,
                            U_exergy,
                            U_feed_exergy,
                            U_eiou_exergy,
                            V_exergy,
                            Y_exergy,
                            r_eiou_exergy))
  }

  out <- matsindf::matsindf_apply(.sutmats, FUN = extend_func,
                                  R_mat = R,
                                  U_mat = U,
                                  U_feed_mat = U_feed,
                                  U_eiou_mat = U_eiou,
                                  V_mat = V,
                                  Y_mat = Y,
                                  phi_vec = phi,
                                  losses_alloc_mat = losses_alloc,
                                  irrev_alloc_mat = irrev_alloc)

  if (is.data.frame(out) & clean_up_df) {
    exergy_cols_to_keep <- out %>%
      matsindf::everything_except(R, U, U_feed, U_eiou,
                                  V, Y, r_eiou, phi,
                                  .symbols = FALSE)
    # We'll need to strip suffixes off column names.
    exergy_df <- out |>
      dplyr::select(dplyr::any_of(exergy_cols_to_keep)) |>
      # Change the EnergyType column to Exergy
      dplyr::mutate(
        "{energy_type}" := exergy
      ) |>
      # Strip .exergy_suffix from end of any column names.
      # Hint obtained from https://stackoverflow.com/questions/45960269/removing-suffix-from-column-names-using-rename-all
      dplyr::rename_with(~ gsub(paste0(.exergy_suffix, "$"), "", .x))
    # Bind the energy and exergy data frames together.
    out <- dplyr::bind_rows(.sutmats, exergy_df) |>
      dplyr::mutate(
        # Eliminate columns that remain
        # from the original input
        "{losses_alloc}" := NULL,
        "{phi}" := NULL,
        "{irrev_alloc}" := NULL
      )
  }
  return(out)
}


#' Extend the final-to-useful details matrices from energy to exergy
#'
#' The details matrices contain (in row and column names)
#' details about the move from the final energy stage to
#' the useful energy stage.
#' Four pieces of information are provided in row and column names:
#' - final energy product,
#' - final demand sector,
#' - useful energy product, and
#' - final-to-useful machine.
#'
#' Two details matrices are available:
#' - `Y_fu_details` and
#' - `U_EIOU_fu_details`.
#'
#' The two matrices correspond to the two ways in which final energy
#' is converted into useful energy:
#' in final demand (`Y_fu_details`) and
#' in energy industry own use (`U_EIOU_fu_details`).
#'
#'
#' The format for the row and column names for both details matrices is identical:
#' - row names
#'     - `RCLabels::arrow_notation`
#'     - prefix: final energy product
#'     - suffix: final demand sector
#'     - example: "Aviation gasoline -> Domestic aviation"
#' - column names
#'     - `RCLabels::from_notation`
#'     - noun: useful energy product
#'     - object of from: final-to-useful machine
#'     - example: "HPL \[from Electric pumps\]"
#'
#' The row and column types match
#' the row and column names.
#' - row types
#'     - `RCLabels::arrow_notation`
#'     - prefix: "Product"
#'     - suffix: "Industry"
#'     - specifically: "Product -> Industry"
#' - column types
#'     - `RCLabels::from_notation`
#'     - noun: "Product"
#'     - object of from: "Industry"
#'     - specifically: "Product \[from Industry\]"
#'
#' The energy stage of the entries in the details matrices are indicated
#' by the entry in the `EnergyType` column,
#' typically "Useful".
#'
#' If either of the energy details matrices are `NULL`,
#' the exergy matrix returned from this function is also `NULL`.
#'
#' @param .fu_details_mats A data frame containing details matrices.
#' @param Y_fu_details The name of the column of `fu_details_mats` containing details matrices or a details matrix.
#' @param U_eiou_fu_details The name of the column of `fu_details_mats` containing details matrices or a details matrix.
#' @param phi The name of the column of `fu_details_mats` containing phi vectors or a phi vector.
#' @param clean_up_df When `.fu_details_mats` is a data frame, tells whether to `tidyr::pivot_longer()` the result,
#'                    remove no-longer-needed input column `phi`, and
#'                    fill the `energy_type` column with "X" for the exergy versions of the ECC matrices.
#'                    Default is `TRUE`.
#' @param .exergy_suffix The string suffix to be appended to exergy versions of ECC matrices.
#' @param mat_piece The piece of details matrix column names
#'                  which are to be matched against names in the `phi` vector.
#'                  Default is "noun", meaning that the part before " \[from XYZ\]" will be matched.
#' @param phi_piece The piece of names in the `phi` vector against which
#'                  column names for the details matrices
#'                  are to be matched.
#'                  Default is "all", meaning that entire names are to be matched.
#' @param energy_type The name of the EnergyType column in `.fu_details_mats`.
#'                    Default is `Recca::psut_cols$energy_type`.
#' @param mat_col_notation The notation for the column labels of the details matrices.
#'                         Default is `RCLabels::from_notation`.
#' @param mat_colname_preposition The prepositions to be used for details matrix column notation.
#'                                Default is `RCLabels::prepositions_list[[which(RCLabels::prepositions_list == "from")]]`.
#' @param Y_fu_details_colname The name of the column in `.fu_details_mats` containing `Y_fu_details` matrices.
#' @param U_eiou_fu_details_colname The name of the column in `.fu_details_mats` containing `U_EIOU_fu_details` matrices.
#' @param phi_colname The name of the column in `.fu_details_mats` containing `phi` vectors.
#' @param energy,exergy String representing energy and exergy in the `energy_type` column.
#'                      Defaults are `Recca::energy_types$e` and `Recca::energy_types$x`, respectively.
#' @param industry_type,product_type Industry and product row and column types.
#'                                   Defaults are `IEATools::row_col_types$industry` and `IEATools::row_col_types$product`, respectively.
#'
#' @return A version of `.fu_details_mats` containing details matrices in exergy terms.
#'
#' @export
#'
#' @examples
#' details_mat <- Matrix::sparseMatrix(
#'   i = c(1, 2, 3),
#'   j = c(1, 3, 2),
#'   x = c(10, 20, 100),
#'   dimnames = list(c("Electricity -> Households",
#'                     "Electricity -> Industry",
#'                     "Natural gas -> Households"),
#'                   c("Light [from Electric lamps]",
#'                     "MTH.100.C [from Furnaces]",
#'                     "KE [from Fans]"))) |>
#'   matsbyname::setrowtype("Product -> Industry") |>
#'   matsbyname::setcoltype("Product [from Industry]")
#' phi_vec <- Matrix::sparseMatrix(
#'   i = c(1, 2, 3, 4),
#'   j = c(1, 1, 1, 1),
#'   x = c(1.0, 1-(25+273.15)/(100+273.15), 0.96, 1-(25+273.15)/(1000+273.15)),
#'   dimnames = list(c("KE", "MTH.100.C", "Light", "HTH.1000.C"),
#'                   "phi")) |>
#'   matsbyname::setrowtype("Product") |>
#'   matsbyname::setcoltype("phi")
#' extend_fu_details_to_exergy(Y_fu_details = details_mat,
#'                             U_eiou_fu_details = details_mat,
#'                             phi = phi_vec)
extend_fu_details_to_exergy <- function(.fu_details_mats = NULL,
                                         Y_fu_details = Recca::psut_cols$Y_fu_details,
                                         U_eiou_fu_details = Recca::psut_cols$U_eiou_fu_details,
                                         clean_up_df = TRUE,
                                         phi = Recca::psut_cols$phi,
                                         .exergy_suffix = "_exergy",
                                         mat_piece = "noun",
                                         phi_piece = "all",
                                         energy_type = Recca::psut_cols$energy_type,
                                         mat_col_notation = RCLabels::from_notation,
                                         mat_colname_preposition = RCLabels::prepositions_list[[which(RCLabels::prepositions_list == "from")]],
                                         # Column names
                                         Y_fu_details_colname = Recca::psut_cols$Y_fu_details,
                                         U_eiou_fu_details_colname = Recca::psut_cols$U_eiou_fu_details,
                                         phi_colname = Recca::psut_cols$phi,
                                         energy = Recca::energy_types$e,
                                         exergy = Recca::energy_types$x,
                                         industry_type = IEATools::row_col_types$industry,
                                         product_type = IEATools::row_col_types$product) {

  # Check if .fu_details_mats is a data frame and we don't have the required columns.
  # This is probably a country without Y and without U_eiou (there are some).
  # In this case, return NULL.
  if (is.data.frame(.fu_details_mats)) {
    if (! (Y_fu_details_colname %in% colnames(.fu_details_mats)) &
        ! (U_eiou_fu_details_colname %in% colnames(.fu_details_mats))) {
      return(NULL)
    }
  }

  Y_fu_details_X_name <- paste0(Y_fu_details_colname, .exergy_suffix)
  U_EIOU_fu_details_X_name <- paste0(U_eiou_fu_details_colname, .exergy_suffix)

  # Check that all columns in .fu_details_mats contain "E" for EnergyType, if the column exists.
  if (is.data.frame(.fu_details_mats)) {
    if (energy_type %in% names(.fu_details_mats)) {
      # Check that all energy types are "E".
      bad_rows <- .fu_details_mats %>%
        dplyr::filter(.data[[energy_type]] != energy) %>%
        dplyr::mutate(
          # Remove matrix columns to leave only metadata columns
          # in preparation for creating an error message.
          "{Y_fu_details_colname}" := NULL,
          "{U_eiou_fu_details_colname}" := NULL,
        )
      if (nrow(bad_rows) > 0) {
        err_msg <- paste0("In Recca::extend_fu_details_to_exergy(), non-energy rows were found: ",
                          matsindf::df_to_msg(bad_rows))
        stop(err_msg)
      }
    }
  }

  extend_func <- function(Y_fu_details_mat, U_eiou_fu_details_mat, phi_vec) {

    # When we get here, we should have single matrices
    # For each of these matrices, ensure that rowtypes and coltypes match.
    # The biggest problem is likely to be
    # Y_fu_details_mat and U_eiou_fu_details_mat.
    # They are likely to have
    # rowtype: Product -> Industry
    # coltype: Product [from Industry]
    # However, phi_vec is likely to have
    # rowtype: Product.
    # If phi_vec has rowtype of Product and both details mats have
    # rowtype of Product [from Industry],
    # change phi_vec to have
    # rowtype Product [from Industry]
    # so that the multiplication will work.

    rtp <- matsbyname::rowtype(phi_vec) # Probably "Product"
    ctY <- matsbyname::coltype(Y_fu_details_mat) # Probably "Product [from Industry]"
    ctU <- matsbyname::coltype(U_eiou_fu_details_mat) # Probably "Product [from Industry]"
    expected_coltype_YU <- RCLabels::paste_pref_suff(pref = product_type,
                                                     suff = industry_type,
                                                     notation = mat_col_notation)

    # For each of these multiplications, we first trim phi_vec to contain only
    # the energy products needed for converting to exergy.
    # Doing this avoids expanding the Y_fu_details and U_eiou_details matrices to all energy products,
    # thereby reducing computational complexity and memory consumption.

    # Y_fu_details * phi_hat
    if (is.null(Y_fu_details_mat)) {
      Y_fu_details_X_mat <- NULL
    } else {
      phi_vec_Y <- phi_vec
      if (!is.null(ctY) & !is.null(rtp)) {
        if (ctY == expected_coltype_YU & rtp == product_type) {
          # In this situation, we want to set rowtype
          # and coltype of phi_vec_Y to expected_coltype
          # so that multiplication can occur and so that the
          # resulting matrix product maintains original coltype
          # of "Product [from Industry]".
          phi_vec_Y <- matsbyname::setrowtype(phi_vec_Y, expected_coltype_YU)
        }
      }
      Y_fu_details_X_mat <- extend_one_matrix_to_exergy(m = Y_fu_details_mat,
                                                        phi_vec = phi_vec_Y,
                                                        product_margin = 2,
                                                        m_piece = mat_piece,
                                                        phi_piece = phi_piece,
                                                        notation = mat_col_notation,
                                                        prepositions = mat_colname_preposition) |>
        purrr::pluck(1)
    }

    # U_eiou_fu_details * phi_hat
    if (is.null(U_eiou_fu_details_mat)) {
      U_EIOU_fu_details_X_mat <- NULL
    } else {
      phi_vec_U <- phi_vec
      if (!is.null(ctU) & !is.null(rtp)) {
        if (ctU == expected_coltype_YU & rtp == product_type) {
          # In this situation, we want to set rowtype
          # and coltype of phi_vec_Y to expected_coltype
          # so that multiplication can occur and so that the
          # resulting matrix product maintains original coltype
          # of "Product [from Industry]".
          phi_vec_U <- matsbyname::setrowtype(phi_vec_U, expected_coltype_YU)
        }
      }
      U_EIOU_fu_details_X_mat <- extend_one_matrix_to_exergy(m = U_eiou_fu_details_mat,
                                                             phi_vec = phi_vec_U,
                                                             product_margin = 2,
                                                             m_piece = mat_piece,
                                                             phi_piece = phi_piece,
                                                             notation = mat_col_notation,
                                                             prepositions = mat_colname_preposition) |>
        purrr::pluck(1)
    }

    # Create the list of items to return
    list(Y_fu_details_X_mat,
         U_EIOU_fu_details_X_mat) |>
      magrittr::set_names(c(Y_fu_details_X_name,
                            U_EIOU_fu_details_X_name))
  }


  out <- matsindf::matsindf_apply(.fu_details_mats, FUN = extend_func,
                                  Y_fu_details_mat = Y_fu_details,
                                  U_eiou_fu_details_mat = U_eiou_fu_details,
                                  phi_vec = phi)

  if (is.data.frame(out) & clean_up_df) {
    cols_to_keep <- out |>
      matsindf::everything_except(Y_fu_details_colname,
                                  U_eiou_fu_details_colname,
                                  phi_colname,
                                  .symbols = FALSE)
    # We'll need to strip suffixes off column names.
    exergy_df <- out |>
      dplyr::select(dplyr::any_of(cols_to_keep)) |>
      # Change the EnergyType column to Exergy
      dplyr::mutate(
        "{energy_type}" := exergy
      ) |>
      # Strip sep_useful from end of any column names.
      # Hint obtained from https://stackoverflow.com/questions/45960269/removing-suffix-from-column-names-using-rename-all
      dplyr::rename_with(~ gsub(paste0(.exergy_suffix, "$"), "", .x))
    # Bind the energy and exergy data frames together.
    out <- dplyr::bind_rows(.fu_details_mats, exergy_df) |>
      dplyr::mutate(
        # Eliminate the phi column that is still present in the energy rows
        "{phi_colname}" := NULL
      )
  }

  return(out)
}


#' Convert one matrix from energy to exergy
#'
#' A helper function for
#' [extend_to_exergy()]
#' and
#' [extend_fu_details_to_exergy()]
#' that is beneficial in other circumstances, too.
#'
#' @param .df An optional `matsindf` data frame.
#' @param m An energy matrix to be converted to exergy or
#'          the name of a column in `.df` with the same.
#' @param phi_vec A vector of exergy-to-energy ratios (phi) or
#'                the name of a column in `.df` with the same.
#' @param product_margin An integer of length `1`,
#'                       the margin of `m` containing products,
#'                       `1` means rows, `2` means columns.
#' @param m_piece A character vector of length `1`,
#'                the piece of row and column names of `m`
#'                against which row names of the `phi` vector is to be matched.
#'                Default is "all", meaning that entire names are to be matched.
#' @param phi_piece A character vector of length `1`,
#'                  the piece of row names in the `phi` vector against which
#'                  row and column names for `m`
#'                  is to be matched.
#'                  Default is "all", meaning that entire names are to be matched.
#' @param notation The nomenclature for the row and column labels.
#'                 Default is `RCLabels::bracket_notation`.
#' @param prepositions The prepositions to be used row and column notation.
#'                     Default is `RCLabels::prepositions_list`.
#' @param out_colname The name of the output column to be added to the right of `.df`.
#'                    Default is "m_exergy".
#'
#' @returns A matrix with same size as `m` but converted from energy to exergy
#'          or when `.df` is not `NULL`,
#'          `.df` with a column of matrices appended at the right.
#'
#' @export
#'
#' @examples
#' sutmats <- UKEnergy2000mats |>
#'   # Put in wide-by-matrix format.
#'   tidyr::spread(key = matrix.name, value = matrix) |>
#'   # Eliminate services ECCs.
#'   dplyr::filter(LastStage %in% c("Final", "Useful")) |>
#'   dplyr::mutate(
#'     phi = RCLabels::make_list(Recca::phi_vec, n = dplyr::n(), lenx = 1)
#'   )
#' res <- sutmats |>
#'   extend_one_matrix_to_exergy(m = "R",
#'                               phi_vec = "phi",
#'                               product_margin = 2)
#' colnames(res)
extend_one_matrix_to_exergy <- function(.df = NULL,
                                        m,
                                        phi_vec,
                                        product_margin,
                                        m_piece = "all",
                                        phi_piece = "all",
                                        notation = RCLabels::bracket_notation,
                                        prepositions = RCLabels::prepositions_list,
                                        # Output name
                                        out_colname = "m_exergy") {

  # Ensure that we have a valid value for product_margin
  assertthat::assert_that(length(product_margin) == 1)
  assertthat::assert_that(product_margin %in% c(1,2))

  exergy_func <- function(this_m, this_phi) {
    # Verify that we have a column vector for phi_vec
    assertthat::assert_that(ncol(this_phi) == 1)

    # When the product is on the columns (margin == 2),
    # we need this_phi to be a row vector.
    if (product_margin == 2) {
      this_phi <- matsbyname::transpose_byname(this_phi)
    }

    # For this multiplication, we first trim phi_vec to contain only
    # the energy products needed for converting to exergy.
    # Doing this avoids expanding .m rows or columns,
    # thereby reducing computational complexity and memory consumption.
    # this_phi_hat <- matsbyname::vec_from_store_byname(a = this_m,
    #                                                   v = this_phi,
    #                                                   a_piece = m_piece,
    #                                                   v_piece = phi_piece,
    #                                                   notation = notation,
    #                                                   prepositions = prepositions,
    #                                                   margin = product_margin) |>
    #   matsbyname::hatize_byname(keep = "rownames")
    this_phi_vec <- matsbyname::mat_from_store_byname(a = this_m,
                                                      v = this_phi,
                                                      a_piece = m_piece,
                                                      v_piece = phi_piece,
                                                      notation = notation,
                                                      prepositions = prepositions,
                                                      margin = product_margin,
                                                      margin_v = product_margin)
    if (product_margin == 1) {
      this_phi_hat <- this_phi_vec |>
        matsbyname::hatize_byname(keep = "rownames")
      # Products in m are in rows. Pre-multiply by phi_hat.
      mx <- matsbyname::matrixproduct_byname(this_phi_hat, this_m)
    } else {
      this_phi_hat <- this_phi_vec |>
        matsbyname::hatize_byname(keep = "colnames")
      # Products in m are in columns. Post-multiply by phi_hat.
      mx <- matsbyname::matrixproduct_byname(this_m, this_phi_hat)
    }
    # Create the list and return.
    list(mx) |>
      magrittr::set_names(out_colname)
  }

  out <- matsindf::matsindf_apply(.df, FUN = exergy_func,
                                  this_m = m,
                                  this_phi = phi_vec)
}



