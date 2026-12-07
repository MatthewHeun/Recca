# In these tests,
# S is sector, Ef is final energy, Eu is useful energy.

test_that("calc_C_Y_C_EIOU() works as expected with simple countries", {

  Yfudetails_A <- matrix(c(20, 34.5, 0,
                           0, 0, 0,
                           0, 0, 0,
                           0, 0, 22.5),
                         byrow = TRUE,
                         nrow = 4, ncol = 3,
                         dimnames = list(c("Ef1 -> S1", "Ef1 -> S2", "Ef2 -> S1", "Ef2 -> S2"),
                                         c("Eu1 [from M1]", "Eu2 [from M2]", "Eu3 [from M3]"))) |>
    matsbyname::setrowtype("Product -> Industry") |>
    matsbyname::setcoltype("Product [from Industry]")
  etai_vec_A <- matrix(c(0.2,
                         0.3,
                         0.5),
                       dimnames = list(c("M1 -> Eu1",
                                         "M2 -> Eu2",
                                         "M3 -> Eu3"), "col")) |>
    matsbyname::setrowtype("Industry") |>
    matsbyname::setcoltype("eta_i")
  # For simplicity, assume that Y_EIOU_f is the same as Yf.
  U_EIOU_fu_details_A <- Yfudetails_A

  df_A <- tibble::tibble(Country = "A",
                         Year = 1971,
                         Y_fu_details = list(Yfudetails_A),
                         U_EIOU_fu_details = list(U_EIOU_fu_details_A),
                         eta_i = list(etai_vec_A))

  res_A <- df_A |>
    calc_C_Y_C_EIOU()

  expected_C_Y_A <- matrix(c(0.465116279, 0.534883721, 0,
                             0, 0, 0,
                             0, 0, 0,
                             0, 0, 1),
                           byrow = TRUE,
                           nrow = 4, ncol = 3,
                           dimnames = list(c("Ef1 -> S1",
                                             "Ef1 -> S2",
                                             "Ef2 -> S1",
                                             "Ef2 -> S2"),
                                           c("M1 -> Eu1",
                                             "M2 -> Eu2",
                                             "M3 -> Eu3"))) |>
    matsbyname::setrowtype("Product -> Industry") |>
    matsbyname::setcoltype("Industry -> Product")
  # Make sure we lose the Country column (it is aggregated)
  expect_true(!("Country" %in% names(res_A)))
  # But preserve other metadata columns, such as Year
  expect_true(res_A$Year[[1]] == 1971)
  expect_true(matsbyname::difference_byname(res_A$C_Y[[1]], expected_C_Y_A) |>
                matsbyname::iszero_byname())
  expect_true(matsbyname::difference_byname(res_A$C_EIOU[[1]], expected_C_Y_A) |>
                matsbyname::iszero_byname())
  expect_equal(matsbyname::rowtype(res_A$C_Y[[1]]),
               matsbyname::rowtype(expected_C_Y_A))
  expect_equal(matsbyname::coltype(res_A$C_Y[[1]]),
               matsbyname::coltype(expected_C_Y_A))

  # Country B information
  Yfudetails_B <- matrix(c(50, 20, 0,
                           0, 0, 0,
                           0, 0, 0,
                           0, 0, 8),
                         byrow = TRUE,
                         nrow = 4, ncol = 3,
                         dimnames = list(c("Ef1 -> S1", "Ef1 -> S2", "Ef2 -> S1", "Ef2 -> S2"),
                                         c("Eu1 [from M1]", "Eu2 [from M2]", "Eu3 [from M3]"))) |>
    matsbyname::setrowtype("Product -> Industry") |>
    matsbyname::setcoltype("Product [from Industry]")
  etai_vec_B <- matrix(c(0.25,
                         0.2,
                         0.4),
                       dimnames = list(c("M1 -> Eu1",
                                         "M2 -> Eu2",
                                         "M3 -> Eu3"), "col")) |>
    matsbyname::setrowtype("Industry") |>
    matsbyname::setcoltype("eta_i")
  # For simplicity, assume that Y_EIOU_f is the same as Yf.
  U_EIOU_fu_details_B <- Yfudetails_B

  df_B <- tibble::tibble(Country = "B",
                         Year = 1971,
                         Y_fu_details = list(Yfudetails_B),
                         U_EIOU_fu_details = list(U_EIOU_fu_details_B),
                         eta_i = list(etai_vec_B))

  res_B <- df_B |>
    calc_C_Y_C_EIOU()
  expected_C_Y_B <- matrix(c(2/3, 1/3, 0,
                             0, 0, 0,
                             0, 0, 0,
                             0, 0, 1),
                           byrow = TRUE,
                           nrow = 4, ncol = 3,
                           dimnames = list(c("Ef1 -> S1",
                                             "Ef1 -> S2",
                                             "Ef2 -> S1",
                                             "Ef2 -> S2"),
                                           c("M1 -> Eu1",
                                             "M2 -> Eu2",
                                             "M3 -> Eu3"))) |>
    matsbyname::setrowtype("Product -> Industry") |>
    matsbyname::setcoltype("Industry -> Product")
  # Make sure we lose the Country column
  expect_true(!("Country" %in% names(res_B)))
  # But preserve other metadata columns, such as Year
  expect_true(res_B$Year[[1]] == 1971)
  expect_true(matsbyname::difference_byname(res_B$C_Y[[1]], expected_C_Y_B) |>
                matsbyname::iszero_byname())
  expect_true(matsbyname::difference_byname(res_B$C_EIOU[[1]], expected_C_Y_B) |>
                matsbyname::iszero_byname())


  # Manually sum the two countries
  Yfudetails_AB <- matsbyname::sum_byname(Yfudetails_A, Yfudetails_B)
  U_EIOU_fu_details_AB <- matsbyname::sum_byname(U_EIOU_fu_details_A, U_EIOU_fu_details_B)
  etai_vec_AB <- matrix(c(70/300,
                          54.5/215,
                          30.5/65),
                        nrow = 3, ncol= 1,
                        dimnames = list(c("M1 -> Eu1",
                                          "M2 -> Eu2",
                                          "M3 -> Eu3"), "col")) |>
    matsbyname::setcoltype("Industry -> Product")

  df_AB <- tibble::tibble(Country = "AB",
                          Year = 1971,
                          Y_fu_details = list(Yfudetails_AB),
                          U_EIOU_fu_details = list(U_EIOU_fu_details_AB),
                          eta_i = list(etai_vec_AB))

  res_AB <- df_AB |>
    calc_C_Y_C_EIOU()

  expected_C_Y_AB <- matrix(c(0.582524272, 0.417475728, 0,
                              0, 0, 0,
                              0, 0, 0,
                              0, 0, 1),
                            byrow = TRUE,
                            nrow = 4, ncol = 3,
                            dimnames = list(c("Ef1 -> S1",
                                              "Ef1 -> S2",
                                              "Ef2 -> S1",
                                              "Ef2 -> S2"),
                                            c("M1 -> Eu1",
                                              "M2 -> Eu2",
                                              "M3 -> Eu3"))) |>
    matsbyname::setrowtype("Product -> Industry") |>
    matsbyname::setcoltype("Industry -> Product")

  # Make sure we lose the Country column
  expect_true(!("Country" %in% names(res_AB)))
  # But preserve other metadata columns, such as Year
  expect_true(res_AB$Year[[1]] == 1971)
  expect_true(matsbyname::difference_byname(res_AB$C_Y[[1]], expected_C_Y_AB) |>
                matsbyname::iszero_byname())
  expect_true(matsbyname::difference_byname(res_AB$C_EIOU[[1]], expected_C_Y_AB) |>
                matsbyname::iszero_byname())


  # Now try in a data frame in which aggregation will occur automatically
  df_AB2 <- dplyr::bind_rows(df_A, df_B)

  res_AB2 <- df_AB2 |>
    calc_C_Y_C_EIOU()
  # Make sure we lose the Country column
  expect_true(!("Country" %in% names(res_AB2)))
  # But preserve other metadata columns, such as Year
  expect_true(res_AB2$Year[[1]] == 1971)
  expect_true(matsbyname::difference_byname(res_AB2$C_Y[[1]], expected_C_Y_AB) |>
                matsbyname::iszero_byname())
  expect_true(matsbyname::difference_byname(res_AB2$C_EIOU[[1]], expected_C_Y_AB) |>
                matsbyname::iszero_byname())

  # Now try without aggregating
  df_AB_separate <- dplyr::bind_rows(df_A, df_B)
  res_AB_separate <- df_AB_separate |>
    calc_C_Y_C_EIOU(aggregate = FALSE)
  expect_equal(res_AB_separate$C_Y[[1]], matsbyname::clean_byname(expected_C_Y_A))
  expect_equal(res_AB_separate$C_Y[[2]], expected_C_Y_B)
})


test_that("calc_C_Y_C_EIOU() works with a zero Y or U_EIOU matrices", {
  Yfudetails_A <- matrix(c(20, 34.5, 0,
                           0, 0, 0,
                           0, 0, 0,
                           0, 0, 22.5),
                         byrow = TRUE,
                         nrow = 4, ncol = 3,
                         dimnames = list(c("Ef1 -> S1", "Ef1 -> S2", "Ef2 -> S1", "Ef2 -> S2"),
                                         c("Eu1 [from M1]", "Eu2 [from M2]", "Eu3 [from M3]"))) |>
    matsbyname::setrowtype("Product -> Industry") |>
    matsbyname::setcoltype("Product [from Industry]")
  etai_vec_A <- matrix(c(0.2,
                         0.3,
                         0.5),
                       dimnames = list(c("M1 -> Eu1",
                                         "M2 -> Eu2",
                                         "M3 -> Eu3"), "col")) |>
    matsbyname::setrowtype("Industry") |>
    matsbyname::setcoltype("eta_i")
  # We now assume U_EIOU is a zero matrix.
  U_EIOU_fu_details_A <- Yfudetails_A * 0

  df_1 <- tibble::tibble(Country = "A",
                         Year = 1971,
                         Y_fu_details = list(Yfudetails_A),
                         U_EIOU_fu_details = list(U_EIOU_fu_details_A),
                         eta_i = list(etai_vec_A))

  res_1 <- df_1 |>
    calc_C_Y_C_EIOU()

  # Make sure we lose the Country column (it is aggregated)
  expect_true(!("Country" %in% names(res_1)))
  # But preserve other metadata columns, such as Year
  expect_true(res_1$Year[[1]] == 1971)
  expect_true(res_1$C_EIOU[[1]] |>
                matsbyname::iszero_byname())
  expect_false(res_1$C_Y[[1]] |>
                 matsbyname::iszero_byname())

  df_2 <- tibble::tibble(Country = "A",
                         Year = 1972,
                         # Switch to put the zero matrix in the Y_fu_details slot.
                         Y_fu_details = list(U_EIOU_fu_details_A),
                         U_EIOU_fu_details = list(Yfudetails_A),
                         eta_i = list(etai_vec_A))
  res_2 <- df_2 |>
    calc_C_Y_C_EIOU()
  expect_true(res_2$C_Y[[1]] |>
                matsbyname::iszero_byname())
  expect_false(res_2$C_EIOU[[1]] |>
                matsbyname::iszero_byname())

  # Try with both Y and EIOU details matrices being zero
  df_3 <- tibble::tibble(Country = "A",
                         Year = 1972,
                         # Switch to put the zero matrix in the Y_fu_details slot.
                         Y_fu_details = list(U_EIOU_fu_details_A),
                         U_EIOU_fu_details = list(U_EIOU_fu_details_A),
                         eta_i = list(etai_vec_A))
  res_3 <- df_3 |>
    calc_C_Y_C_EIOU()
  expect_true(res_3$C_Y[[1]] |>
                matsbyname::iszero_byname())
  expect_true(res_3$C_EIOU[[1]] |>
                 matsbyname::iszero_byname())
})

