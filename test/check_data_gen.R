library(rmpw)

data(Riverside)


design_matrix <- Riverside %>%
  rename(
    x_a = pqtrunc50,
    x_b = pqtrunc51,
    x_c = pqtrunc52,
    x_d = pqtrunc53,
    x_e = pqtrunc30,
    x_f = hispanic,
    x_g = pqtrunc49,
    x_h = nevmar,
    x_i = AFDC3660,
    x_j = pqtrunc25,
    x_k = nohsdip,
    x_l = AFDC0_Y1
  ) %>%
  dplyr::select(x_a:x_l)


binary_coefs_A