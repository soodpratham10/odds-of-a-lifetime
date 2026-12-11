library(testthat)
source("../r/multistate.R")
source("../r/decrement.R")
source("../r/multilife.R")
source("../r/reserves.R")
source("../r/expenses.R")
source("../r/pension.R")
source("../r/simulate_company.R")
source("../r/pension_plan.R")

basis <- pension_basis()
# A tiny plan with no exits before 65 and no early retirement: everything is certain
t3 <- service_table(ages = 63:65, early = 65, w = c(0, 0, 0), dis = c(0, 0, 0),
                    death = c(0, 0, 0))

test_that("plan members are generated sensibly", {
  m <- make_plan_members(500, seed = 1)
  expect_equal(nrow(m), 500)
  expect_true(all(m$age >= 25 & m$age <= 60))
  expect_true(all(m$service >= 0 & m$service <= m$age - 22))
  expect_equal(make_plan_members(50, seed = 9), make_plan_members(50, seed = 9))
})

test_that("with no exits, fair contributions keep assets exactly equal to reserves", {
  # One member aged 63, 10 years of service, salary 60,000. The employer hands over
  # the accrued liability; contributions are the normal contributions; interest is 5%.
  # Then assets match the PUC reserve every year, so the company's surplus is just
  # its capital growing at 5%.
  mem <- data.frame(age = 63, service = 10, salary = 60000)
  s <- simulate_pension_plan(mem, basis, t3, mult = 1, horizon = 2, seed = 1)
  expect_equal(attr(s, "al0"), accrued_liability(63, 10, 60000, basis, t3))
  co <- run_company(list(s), capital = 1000, i_earn = 0.05)
  expect_equal(co$surplus, 1000 * 1.05^(1:2))
  # after two years: age 65, 12 years of service, salary 60,000 * 1.03^2
  expect_equal(s$reserve[2], accrued_liability(65, 12, 60000 * 1.03^2, basis, t3))
})

test_that("retirement at 65: the pension by hand", {
  # Aged 64 with 10 years: one more year of service, then retires at 65 on
  # 1.5% x 11 x FAS, where FAS averages the salaries for ages 62, 63, 64:
  # 0.015 * 11 * 60000 * (1.03^-2 + 1.03^-1 + 1) / 3 = 9,614.45
  mem <- data.frame(age = 64, service = 10, salary = 60000)
  s <- simulate_pension_plan(mem, basis, t3, horizon = 2, seed = 1)
  expect_equal(s$claims[2], 0.015 * 11 * 60000 * (1.03^-2 + 1.03^-1 + 1) / 3)
  expect_equal(s$claims[2], 9614.45, tolerance = 1e-6)
  expect_equal(s$premiums[2], 0)                       # no actives left to pay for
  expect_equal(attr(s, "people")$retired_at, 65)
})

test_that("a year with no exits at all keeps every member", {
  mem <- make_plan_members(300, seed = 2)
  s <- simulate_pension_plan(mem, basis, service_table(), horizon = 1, seed = 3,
                             shock = make_shock(1, year = 1, death = 0, disable = 0, lapse = 0))
  expect_equal(s$in_force[1], 300)
  expect_equal(s$events[1], 0)
})

test_that("the fair contribution breaks even, and 80% of it does not", {
  mem <- make_plan_members(1500, seed = 11)
  v <- 1 / 1.05
  pv <- function(s) sum(s$net_flow * v^(1:20)) - v^20 * s$reserve[20]
  fair <- simulate_pension_plan(mem, basis, service_table(), mult = 1, seed = 12)
  low <- simulate_pension_plan(mem, basis, service_table(), mult = 0.8, seed = 12)
  al0 <- attr(fair, "al0")
  expect_true(abs(pv(fair)) < 0.05 * al0)              # random noise only
  expect_true(pv(low) < -0.08 * al0)                   # underfunding shows up
  people <- attr(fair, "people")
  expect_equal(sum(people$state != "dead"), fair$in_force[20])
})

test_that("expected value of the fair contributions", {
  # No exits before 65: the accrued liability handed over plus two normal contributions
  # is exactly what is needed for the reserve at 65, two years later
  mem <- data.frame(age = 63, service = 10, salary = 60000)
  epv <- plan_epv_contributions(mem, basis, t3, horizon = 2)
  expect_equal(epv, 1.05^-2 * accrued_liability(65, 12, 60000 * 1.03^2, basis, t3))
  f <- pension_factors(basis, t3)
  nc <- normal_contribution_fast(63, 10, 60000, basis, t3, f) +
    normal_contribution_fast(64, 11, 60000 * 1.03, basis, t3, f) / 1.05
  expect_equal(epv, accrued_liability(63, 10, 60000, basis, t3) + nc)
  # A simulated plan collects close to the expected amount
  mem <- make_plan_members(600, seed = 404)
  sim <- simulate_pension_plan(mem, basis, service_table(), seed = 5)
  pv <- sum(sim$premiums * 1.05^-(0:19))
  expect_equal(pv, plan_epv_contributions(mem, basis, service_table()), tolerance = 0.05)
})
