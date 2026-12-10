library(testthat)
source("../r/decrement.R")
source("../r/multilife.R")
source("../r/pension.R")

basis <- pension_basis()            # 1.5% accrual, 3-year FAS, 3% salary growth, i = 5%
tab <- service_table()

# ---------- Service table ----------

test_that("service table: dependent rates follow from the independent rates", {
  # At 45: w' = max(0.02, 0.15 exp(-0.07 * 25)), i' = 0.0004 * 1.09^25, d' = Makeham q_45.
  # With three decrements and UDD: q^(w) = w' (1 - (i' + d') / 2 + i' d' / 3)
  w1 <- max(0.02, 0.15 * exp(-0.07 * 25))
  i1 <- 0.0004 * 1.09^25
  d1 <- makeham_q(45, 1)
  k <- match(45, tab$age)
  expect_equal(tab$w[k], w1 * (1 - (i1 + d1) / 2 + i1 * d1 / 3))
  expect_equal(tab$w[k], 0.02601111, tolerance = 1e-6)
  expect_equal(tab$r[k], 0)
})

test_that("service table: retirement only from 60, and everyone left retires at 65", {
  expect_equal(tab$r[match(c(59, 60, 64, 65), tab$age)], c(0, 0.12, 0.12, 1))
  expect_equal(tab$w[match(60, tab$age)], 0)          # no withdrawals once eligible to retire
  expect_equal(unname(unlist(tab[tab$age == 65, c("w", "i", "d")])), c(0, 0, 0))
})

test_that("service counts add up year by year", {
  sc <- service_counts(tab)
  n <- nrow(sc)
  expect_equal(sc$l[1], 100000)
  expect_equal(sc$l[-1], (sc$l - sc$r - sc$w - sc$i - sc$d)[-n])
  expect_equal(sc$r[n], sc$l[n])                      # all actives retire at 65
})

# ---------- Salaries and annuities ----------

test_that("final average salary by hand", {
  # S = 50,000 for the year of age 40; 3% growth. Average of ages 40, 41, 42:
  # 50000 (1 + 1.03 + 1.0609) / 3 = 51,515
  expect_equal(final_average_salary(50000, 40, 43, 3, 0.03), 51515)
  expect_equal(salary_at(50000, 40, 42, 0.03), 50000 * 1.03^2)
})

test_that("annuities and deferred pensions", {
  expect_equal(annuity_due_at(65, 0.05), 13.5498, tolerance = 1e-5)   # SULT value at 5%
  # a deferred pension from 65 valued at 64 is the annuity at 64 minus this year's payment
  expect_equal(deferred_pension_at(64, basis), annuity_due_at(64, 0.05) - 1)
  expect_equal(deferred_pension_at(65, basis), annuity_due_at(65, 0.05))
})

# ---------- Valuing accrued benefits ----------

test_that("pension value matches the hand calculation on a small table", {
  # Ages 63 to 65. At 63: w' = 0.1, d' = 0.01 (dependent: w = 0.0995, d = 0.0095).
  # At 64: half retire at the start of the year; d = 0.01. At 65 all retire.
  # alpha = 2%, FAS = salary = 60,000 (no growth), 10 years of service: pension 12,000.
  t3 <- service_table(ages = 63:65, early = 64, r_early = 0.5,
                      w = c(0.1, 0, 0), dis = c(0, 0, 0), death = c(0.01, 0.01, 0.01))
  b <- pension_basis(alpha = 0.02, fas_years = 1, g = 0)
  v <- 1 / 1.05
  hand <- 0.0995 * v^0.5 * 12000 * deferred_pension_mid(63, b) +    # withdraw mid-year at 63
    0.891 * 0.5 * v * 12000 * 0.96 * annuity_due_at(64, 0.05) +       # retire early at 64
    0.891 * 0.5 * 0.99 * v^2 * 12000 * annuity_due_at(65, 0.05)      # retire at 65
  expect_equal(t3$w[1], 0.0995)
  expect_equal(pension_value(63, 10, 60000, b, t3)$value, hand)
  expect_equal(hand, 147236.54, tolerance = 1e-8)
})

test_that("PUC and TUC: equal with no salary growth, PUC larger with growth", {
  b0 <- pension_basis(g = 0)
  expect_equal(accrued_liability(45, 15, 70000, b0, tab, "PUC"),
               accrued_liability(45, 15, 70000, b0, tab, "TUC"))
  puc <- accrued_liability(45, 15, 70000, basis, tab, "PUC")
  tuc <- accrued_liability(45, 15, 70000, basis, tab, "TUC")
  expect_equal(puc, 117092.56, tolerance = 1e-7)
  expect_equal(tuc, 74667.11, tolerance = 1e-7)
  expect_true(puc > tuc)
  # accrued benefits are proportional to service
  expect_equal(accrued_liability(45, 30, 70000, basis, tab), 2 * puc)
})

test_that("normal contributions", {
  nc_puc <- normal_contribution(45, 15, 70000, basis, tab, "PUC")
  nc_tuc <- normal_contribution(45, 15, 70000, basis, tab, "TUC")
  expect_equal(nc_puc, 7733.00, tolerance = 1e-6)    # about 11.0% of salary
  expect_equal(nc_tuc, 7227.92, tolerance = 1e-6)
  # PUC: the normal contribution is the value of one more year of accrual,
  # less half a year for those who leave mid-year
  f <- pension_factors(basis, tab, "PUC")
  k <- match(45, f$age)
  expect_equal(nc_puc, 70000 * (f$post[k] - 0.5 * f$mid[k]))
  expect_equal(normal_contribution_fast(45, 15, 70000, basis, tab, f), nc_puc)
  expect_equal(15 * 70000 * f$pre[k], accrued_liability(45, 15, 70000, basis, tab))
})

# ---------- Replacement ratios ----------

test_that("replacement ratios, DB and DC", {
  # DB: 35 years in total at 1.5% of a 3-year average, over the final salary:
  # 0.015 * 35 * (1.03^-2 + 1.03^-1 + 1) / 3 = 50.99%
  expect_equal(db_replacement_ratio(45, 15, 70000, basis), 0.5098572, tolerance = 1e-6)
  # DC: 12% of salary from 30 to 65, salaries +3%, fund +5%, annuity costs 14
  rr <- dc_replacement_ratio(0.12, 50000, 30, 65, 0.03, 0.05, 14)
  expect_equal(rr, 0.4450992, tolerance = 1e-6)
  expect_equal(dc_contribution_rate(rr, 50000, 30, 65, 0.03, 0.05, 14), 0.12)
})
