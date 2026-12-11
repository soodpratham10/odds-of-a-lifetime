# Chapter 4 in the game: the Company Pension product.
# Needs pension.R (the valuation) and simulate_company.R (make_shock, as_year_table).
# A closed group of active members: the employer hands over the accrued liability at
# the start, then pays contributions each year: mult times the PUC normal contribution
# of every member who carries on working (mult = 1 is the fair, recommended contribution).

# The plan's members: ages 25 to 60, joined between 22 and their current age,
# salaries 45,000 at 25 growing 3% a year, give or take 15%.
make_plan_members <- function(N, seed = NULL, base_salary = 45000, g = 0.03) {
  if (!is.null(seed)) set.seed(seed)
  age <- sample(25:60, N, replace = TRUE)
  entry <- sapply(age, function(a) sample(22:a, 1))
  salary <- base_salary * (1 + g)^(age - 25) * (0.85 + 0.3 * runif(N))
  data.frame(age = age, service = age - entry, salary = salary)
}

# Each year: retirements at the start (pensions start at once, as an annuity-due),
# then contributions; during the year actives may withdraw or become disabled
# (deferred pension from nra) or die (no benefit). Deferred and retired members die
# at the Makeham rates. Reserves: PUC accrued liability for actives, the value of
# deferred pensions, and annuities for pensioners.
simulate_pension_plan <- function(members, basis, table, mult = 1, i_earn = basis$i,
                                  horizon = 20, seed = NULL, shock = make_shock(horizon)) {
  if (!is.null(seed)) set.seed(seed)
  i_earn <- rep_len(i_earn, horizon)
  f <- pension_factors(basis, table, "PUC")
  pre <- function(a) f$pre[match(a, f$age)]
  ann <- sapply(1:120, function(a) if (a < 20) 0 else annuity_due_at(a, basis$i))
  defer <- sapply(1:basis$nra, function(a) if (a < 20) 0 else deferred_pension_at(a, basis))
  N <- nrow(members)
  age <- members$age
  n <- members$service
  S <- members$salary
  state <- rep("active", N)
  B <- numeric(N)
  retired_at <- rep(NA, N)
  m <- basis$fas_years
  al0 <- sum(n * S * pre(age))
  rows <- matrix(0, nrow = horizon, ncol = 8)
  for (k in seq_len(horizon)) {
    # retirements at the start of the year
    for (j in which(state == "active")) {
      if (runif(1) < table$r[match(age[j], table$age)]) {
        B[j] <- basis$alpha * n[j] * final_average_salary(S[j], age[j], age[j], m, basis$g) *
          (1 - basis$reduction * (basis$nra - age[j]))
        state[j] <- "retired"
        retired_at[j] <- age[j]
      }
    }
    state[state == "deferred" & age >= basis$nra] <- "retired"
    act <- which(state == "active")
    contrib <- 0
    for (j in act) contrib <- contrib + mult * normal_contribution_fast(age[j], n[j], S[j], basis, table, f)
    pensions <- sum(B[state == "retired"])
    premiums <- contrib + if (k == 1) al0 else 0
    net <- (premiums - pensions) * (1 + i_earn[k])
    # pensioners' deaths: actual and expected, for monitoring
    old <- which(state %in% c("deferred", "retired"))
    q_old <- vapply(age[old], function(a) makeham_q(a, 1), numeric(1))
    expected <- sum(q_old)
    died_old <- old[runif(length(old)) < pmin(q_old * shock$death[k], 1)]
    # actives: mid-year exits
    for (j in act) {
      r <- match(age[j], table$age)
      p_w <- table$w[r] * shock$lapse[k]
      p_i <- table$i[r] * shock$disable[k]
      p_d <- table$d[r] * shock$death[k]
      u <- runif(1)
      if (u < p_w + p_i) {
        B[j] <- basis$alpha * (n[j] + 0.5) * final_average_salary(S[j], age[j], age[j] + 1, m, basis$g)
        state[j] <- "deferred"
      } else if (u < p_w + p_i + p_d) {
        state[j] <- "dead"
      } else {
        n[j] <- n[j] + 1
        S[j] <- S[j] * (1 + basis$g)
      }
    }
    state[died_old] <- "dead"
    alive <- state != "dead"
    age[alive] <- age[alive] + 1
    reserve <- 0
    for (j in which(alive)) {
      reserve <- reserve + switch(state[j],
        active = n[j] * S[j] * pre(age[j]),
        deferred = B[j] * defer[min(age[j], basis$nra)],
        retired = B[j] * ann[age[j]])
    }
    rows[k, ] <- c(premiums, 0, pensions, net, reserve, sum(alive), length(died_old), expected)
  }
  out <- as_year_table(rows)
  attr(out, "people") <- data.frame(id = seq_len(N), start_age = members$age, state = state,
                                    retired_at = retired_at, pension = B)
  attr(out, "al0") <- al0
  out
}

# Expected present value at the start of the fair contributions over the game's horizon:
# the accrued liability handed over now, plus the normal contribution of each member
# still working at the start of each year (after that year's retirements).
plan_epv_contributions <- function(members, basis, table, horizon = 20) {
  f <- pension_factors(basis, table, "PUC")
  v <- 1 / (1 + basis$i)
  total <- 0
  for (j in seq_len(nrow(members))) {
    x <- members$age[j]
    n <- members$service[j]
    S <- members$salary[j]
    total <- total + n * S * f$pre[match(x, f$age)]
    p <- 1
    for (k in 0:(horizon - 1)) {
      a <- x + k
      if (a >= basis$nra) break
      r <- match(a, table$age)
      p <- p * (1 - table$r[r])
      total <- total + p * v^k * normal_contribution_fast(a, n + k, S * (1 + basis$g)^k, basis, table, f)
      p <- p * (1 - table$w[r] - table$i[r] - table$d[r])
    }
  }
  total
}
