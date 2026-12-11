library(testthat)
source("../r/multilife.R")
source("../r/decrement.R")
source("../r/experience.R")
source("../r/pension.R")
source("../r/pension_experience.R")

test_that("withdrawal study SQL on a hand-built group of members", {
  # 1 withdraws at 30.5; 2 is still active at 32; 3 dies at 31.25;
  # 4 joins the study at 31 and becomes disabled at 31.5
  members <- data.frame(member_id = 1:4,
                        entry_age = c(30, 30, 30, 31),
                        exit_age  = c(30.5, 32, 31.25, 31.5),
                        cause     = c("withdrawal", NA, "death", "disability"))
  con <- write_member_db(members, ":memory:")
  study <- query_withdrawal_study(con)
  DBI::dbDisconnect(con)
  # age 30: 0.5 + 1 + 1 = 2.5 years active; age 31: 1 + 0.25 + 0.5 = 1.75 years
  expect_equal(study$age, c(30, 31))
  expect_equal(study$exposure, c(2.5, 1.75))
  expect_equal(study$withdrawals, c(1, 0))
  expect_equal(study$disabilities, c(0, 1))
  expect_equal(study$deaths, c(0, 1))
})

test_that("actual vs expected by hand", {
  # One age with q_w = 0.1, q_i = 0, q_d = 0.1, so m_w = 0.1 / (1 - 0.2 / 2) = 1 / 9
  tab <- data.frame(age = 40, r = 0, w = 0.1, i = 0, d = 0.1)
  study <- data.frame(age = 40, exposure = 90, withdrawals = 12, disabilities = 0, deaths = 6)
  ae <- withdrawal_ae(study, tab)
  expect_equal(ae$expected, 10)
  # observed m_w = 12 / 90 and m_total = 18 / 90 = 0.2, so q_w = (12 / 90) / 1.1
  expect_equal(ae$q_observed, (12 / 90) / 1.1)
})

test_that("simulated members match the service table, and a wave of resignations shows up", {
  tab <- service_table()
  study_ae <- function(w_factor) {
    m <- simulate_plan_experience(tab, n = 20000, obs_years = 5, seed = 2026,
                                  w_factor = w_factor)
    con <- write_member_db(m, ":memory:")
    ae <- withdrawal_ae(query_withdrawal_study(con), tab)
    DBI::dbDisconnect(con)
    ae
  }
  fair <- study_ae(1)
  expect_equal(sum(fair$actual) / sum(fair$expected), 1, tolerance = 0.05)
  expect_equal(fair$q_observed[fair$age == 25], fair$q_assumed[fair$age == 25],
               tolerance = 0.15)
  # A/E sits a little above 1.5: members who leave sooner are active for less of
  # the year than the table assumes, so expected withdrawals come out slightly low
  wave <- study_ae(1.5)
  ratio <- sum(wave$actual) / sum(wave$expected)
  expect_true(ratio > 1.4 && ratio < 1.7)
})
