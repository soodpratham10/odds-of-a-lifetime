# Chapter 4: The Long Wait. Pension mathematics.
# A defined benefit (DB) final salary plan, valued with a service table
# (multiple decrement: withdrawal, disability, death, retirement), plus
# defined contribution (DC) replacement ratios.
# Needs decrement.R (udd_single_to_multiple) and multilife.R (makeham_q, annuities).

# ---------- The plan's rules and the valuation assumptions ----------
#   alpha      accrual rate: pension per year of service, as a share of final average salary
#   fas_years  final average salary is the average of the last fas_years salaries
#   g          salary growth each year (salaries rise at each birthday)
#   i          valuation interest rate
#   nra        normal retirement age (everyone still working retires then)
#   early      earliest retirement age
#   reduction  early retirement reduction per year before nra
pension_basis <- function(alpha = 0.015, fas_years = 3, g = 0.03, i = 0.05,
                          nra = 65, early = 60, reduction = 0.04) {
  list(alpha = alpha, fas_years = fas_years, g = g, i = i,
       nra = nra, early = early, reduction = reduction)
}

# ---------- Service table ----------
# One row per age. Retirement happens at the start of the year of age (before the
# other decrements); withdrawal, disability and death happen during the year.
# w, dis, death: independent (single decrement) rates for each age; the dependent
# rates come from udd_single_to_multiple(). Defaults are my own illustrative rates.
service_table <- function(ages = 20:65, nra = 65, early = 60, r_early = 0.12,
                          w = NULL, dis = NULL, death = NULL) {
  if (is.null(w)) w <- ifelse(ages < early, pmax(0.02, 0.15 * exp(-0.07 * (ages - 20))), 0)
  if (is.null(dis)) dis <- 0.0004 * 1.09^(ages - 20)
  if (is.null(death)) death <- sapply(ages, function(a) makeham_q(a, 1))
  r <- ifelse(ages >= nra, 1, ifelse(ages >= early, r_early, 0))
  dep <- udd_single_to_multiple(cbind(w, dis, death))
  dep[ages >= nra, ] <- 0
  data.frame(age = ages, r = r, w = dep[, 1], i = dep[, 2], d = dep[, 3])
}

# Service table in counts, like a published table: l, then r, w, i, d for each age.
# l_x is the number active at the start of age x, before retirements at x.
service_counts <- function(table, radix = 100000) {
  n <- nrow(table)
  l <- numeric(n)
  l[1] <- radix
  r <- w <- dis <- d <- numeric(n)
  for (k in seq_len(n)) {
    r[k] <- l[k] * table$r[k]
    stay <- l[k] - r[k]
    w[k] <- stay * table$w[k]
    dis[k] <- stay * table$i[k]
    d[k] <- stay * table$d[k]
    if (k < n) l[k + 1] <- stay - w[k] - dis[k] - d[k]
  }
  data.frame(age = table$age, l = l, r = r, w = w, i = dis, d = d)
}

# ---------- Salaries ----------
# S is the salary for the year of age x to x + 1. Salary for the year of age a:
salary_at <- function(S, x, a, g) S * (1 + g)^(a - x)

# Average of the salaries for the years of age from end_age - years to end_age - 1
final_average_salary <- function(S, x, end_age, years, g) {
  mean(salary_at(S, x, (end_age - years):(end_age - 1), g))
}

# ---------- Annuities ----------
# Life annuity-due of 1 a year from age a (Makeham mortality, to age 120)
annuity_due_at <- function(a, i, omega = 120) {
  annuity_due_status(survival_curve(makeham_q(a, omega - a)), i)
}

# Value at age y + 0.5 of a pension of 1 a year starting at nra (a deferred pension
# for a member who leaves in the middle of the year of age y). Uniform deaths within
# the year give the survival from y + 0.5 to y + 1 as (1 - q_y) / (1 - q_y / 2).
deferred_pension_mid <- function(y, basis) {
  q <- makeham_q(y, basis$nra - y)
  surv <- (1 - q[1]) / (1 - q[1] / 2) * prod(1 - q[-1])
  (1 + basis$i)^-(basis$nra - y - 0.5) * surv * annuity_due_at(basis$nra, basis$i)
}

# Value at exact age a (at most nra) of a pension of 1 a year starting at nra
deferred_pension_at <- function(a, basis) {
  if (a >= basis$nra) return(annuity_due_at(a, basis$i))
  q <- makeham_q(a, basis$nra - a)
  (1 + basis$i)^-(basis$nra - a) * prod(1 - q) * annuity_due_at(basis$nra, basis$i)
}

# ---------- Valuing an active member's accrued benefits ----------
# Member active at exact age x with n years of service and salary S for this year.
# Benefits (my own plan design):
#   retirement at age y: alpha n FAS (1 - reduction (nra - y)), as a life annuity-due
#   withdrawal or disability in the year of age y: a deferred pension of alpha n FAS from nra
#   death in service: no benefit
# method "PUC": projected unit method, FAS projected to the exit age
# method "TUC": traditional unit method, FAS from the salaries already earned
# include_now = FALSE leaves out retirement at age x (for a member who carries on working).
# Returns the value and, separately, the value per year of service of this year's
# mid-year exits (used for the normal contribution).
pension_value <- function(x, n, S, basis, table, method = "PUC", include_now = TRUE) {
  stopifnot(method %in% c("PUC", "TUC"))
  v <- 1 / (1 + basis$i)
  g <- basis$g
  m <- basis$fas_years
  fas_now <- final_average_salary(S, x, x, m, g)
  prob <- 1
  total <- 0
  mid_first <- 0
  for (y in x:basis$nra) {
    k <- match(y, table$age)
    t <- y - x
    rr <- if (include_now || y > x) table$r[k] else 0
    fas_ret <- if (method == "TUC") fas_now else final_average_salary(S, x, y, m, g)
    red <- 1 - basis$reduction * (basis$nra - y)
    total <- total + prob * rr * v^t * basis$alpha * n * fas_ret * red * annuity_due_at(y, basis$i)
    prob <- prob * (1 - rr)
    if (y >= basis$nra) break
    fas_mid <- if (method == "TUC") fas_now else final_average_salary(S, x, y + 1, m, g)
    exits <- prob * (table$w[k] + table$i[k]) * v^(t + 0.5) * basis$alpha * fas_mid *
      deferred_pension_mid(y, basis)
    total <- total + n * exits
    if (y == x) mid_first <- exits
    prob <- prob * (1 - table$w[k] - table$i[k] - table$d[k])
  }
  list(value = total, mid_per_service = mid_first)
}

# Accrued liability (the reserve) for one member
accrued_liability <- function(x, n, S, basis, table, method = "PUC") {
  pension_value(x, n, S, basis, table, method)$value
}

# Normal contribution for the year of age x to x + 1, for a member who carries on
# working at x (exits in the year happen mid-year and count half a year of service):
#   C = v p^(tau) (t+1)V - tV + EPV(benefits for mid-year exits)
normal_contribution <- function(x, n, S, basis, table, method = "PUC") {
  k <- match(x, table$age)
  p_tau <- 1 - table$w[k] - table$i[k] - table$d[k]
  now <- pension_value(x, n, S, basis, table, method, include_now = FALSE)
  nxt <- pension_value(x + 1, n + 1, S * (1 + basis$g), basis, table, method)
  p_tau * nxt$value / (1 + basis$i) - now$value + (n + 0.5) * now$mid_per_service
}

# ---------- Fast factors for many members ----------
# With salaries growing at a fixed rate, every value above is n * S times a factor
# that depends only on age. pre: before any retirement at that age; post: for a
# member who carries on working; mid: this year's mid-year exits, per year of service.
pension_factors <- function(basis, table, method = "PUC") {
  ages <- table$age[table$age <= basis$nra]
  pre <- post <- mid <- numeric(length(ages))
  for (k in seq_along(ages)) {
    pre[k] <- pension_value(ages[k], 1, 1, basis, table, method)$value
    if (ages[k] < basis$nra) {
      pv <- pension_value(ages[k], 1, 1, basis, table, method, include_now = FALSE)
      post[k] <- pv$value
      mid[k] <- pv$mid_per_service
    }
  }
  data.frame(age = ages, pre = pre, post = post, mid = mid)
}

# Normal contribution from the factors (same as normal_contribution, much faster)
normal_contribution_fast <- function(x, n, S, basis, table, factors) {
  k <- match(x, table$age)
  f <- match(x, factors$age)
  p_tau <- 1 - table$w[k] - table$i[k] - table$d[k]
  S * (p_tau * (n + 1) * (1 + basis$g) * factors$pre[f + 1] / (1 + basis$i) -
         n * factors$post[f] + (n + 0.5) * factors$mid[f])
}

# ---------- Replacement ratios ----------
# DB: first year's pension over the final year's salary, retiring at nra
db_replacement_ratio <- function(x, n, S, basis) {
  years_left <- basis$nra - x
  fas <- final_average_salary(S, x, basis$nra, basis$fas_years, basis$g)
  final_salary <- salary_at(S, x, basis$nra - 1, basis$g)
  basis$alpha * (n + years_left) * fas / final_salary
}

# DC: a share `rate` of each year's salary is paid in at the start of each year
# until nra and earns i_fund; at nra the fund buys a life annuity-due costing annuity.
dc_replacement_ratio <- function(rate, S, x, nra, g, i_fund, annuity) {
  k <- 0:(nra - x - 1)
  fund <- sum(rate * S * (1 + g)^k * (1 + i_fund)^(nra - x - k))
  (fund / annuity) / (S * (1 + g)^(nra - x - 1))
}

# DC: the contribution rate needed to reach a target replacement ratio
dc_contribution_rate <- function(target, S, x, nra, g, i_fund, annuity) {
  target / dc_replacement_ratio(1, S, x, nra, g, i_fund, annuity)
}
