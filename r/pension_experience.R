# Chapter 4: the plan's own experience. A withdrawal study by age, in SQL.
# Needs experience.R (read_sql) and pension.R (service_table).
# One row per member, observed from entry_age to exit_age (ages with fractions).
# cause is "withdrawal", "disability" or "death", or NA if the member was still
# active when observation stopped (end of the study, or reaching early retirement).

# Simulate n members followed for obs_years with the service table's dependent rates.
# Under UDD in the multiple decrement table an exit is equally likely at any time in
# the year. w_factor scales withdrawals: 1.5 is a wave of resignations.
simulate_plan_experience <- function(table, n, obs_years, seed = NULL, early = 60,
                                     w_factor = 1) {
  if (!is.null(seed)) set.seed(seed)
  start <- sample(20:(early - 1), n, replace = TRUE)
  age <- start
  exit_age <- rep(NA_real_, n)
  cause <- rep(NA_character_, n)
  active <- rep(TRUE, n)
  for (k in seq_len(obs_years)) {
    at_early <- active & age >= early
    exit_age[at_early] <- age[at_early]
    active[at_early] <- FALSE
    j <- which(active)
    r <- match(age[j], table$age)
    p_w <- table$w[r] * w_factor
    p_i <- table$i[r]
    p_d <- table$d[r]
    u <- runif(length(j))
    leave <- u < p_w + p_i + p_d
    cause[j[leave]] <- ifelse(u[leave] < p_w[leave], "withdrawal",
                              ifelse(u[leave] < p_w[leave] + p_i[leave], "disability", "death"))
    exit_age[j[leave]] <- age[j[leave]] + runif(sum(leave))
    active[j[leave]] <- FALSE
    age[active] <- age[active] + 1
  }
  exit_age[active] <- age[active]
  data.frame(member_id = seq_len(n), entry_age = start, exit_age = exit_age, cause = cause)
}

# Create the SQLite table of members. Returns the connection.
write_member_db <- function(members, path = ":memory:") {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "DROP TABLE IF EXISTS member")
  DBI::dbExecute(con, read_sql("member_schema.sql"))
  DBI::dbWriteTable(con, "member", members, append = TRUE)
  con
}

# Run the study query: years active (central exposure) and exits by cause, by age
query_withdrawal_study <- function(con) {
  DBI::dbGetQuery(con, read_sql("withdrawal_study.sql"))
}

# Actual vs expected withdrawals by age. Under UDD in the multiple decrement table a
# member active at x is active for 1 - q_total / 2 of the year on average, so the
# assumed central rate is m_w = q_w / (1 - q_total / 2) and expected = exposure * m_w.
# Turned round, the observed q_w = m_w / (1 + m_total / 2).
withdrawal_ae <- function(study, table) {
  r <- match(study$age, table$age)
  q_total <- table$w[r] + table$i[r] + table$d[r]
  m_w <- table$w[r] / (1 - q_total / 2)
  m_obs <- study$withdrawals / study$exposure
  m_total <- (study$withdrawals + study$disabilities + study$deaths) / study$exposure
  data.frame(age        = study$age,
             exposure   = study$exposure,
             actual     = study$withdrawals,
             expected   = study$exposure * m_w,
             q_observed = m_obs / (1 + m_total / 2),
             q_assumed  = table$w[r])
}
