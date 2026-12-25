Did the Grant Grow the Firms? A Replication of McKenzie (2017)
================
Amir Azlan
December 2026

- [1. Summary](#1-summary)
- [2. Design](#2-design)
- [3. Data and variable construction](#3-data-and-variable-construction)
- [4. Specification](#4-specification)
- [5. Main results](#5-main-results)
  - [Check against the published
    tables](#check-against-the-published-tables)
  - [Do the effects fade?](#do-the-effects-fade)
  - [Where in the distribution](#where-in-the-distribution)
- [6. Baseline balance](#6-baseline-balance)
- [7. Attrition](#7-attrition)
- [8. What this means for a program
  funder](#8-what-this-means-for-a-program-funder)
- [9. Adapting this to an Economic Development
  Corporation](#9-adapting-this-to-an-economic-development-corporation)
- [10. Reproducibility](#10-reproducibility)

# 1. Summary

McKenzie (2017, *American Economic Review*) evaluates Nigeria’s YouWiN!
business plan competition, in which randomly selected applicants
received a large grant. Because winners were drawn by lottery from a
pool of comparable applicants, the comparison group is a credible
counterfactual, and the effect of the grant can be read directly from
differences between winners and non-winners.

This document **replicates the paper’s core results from the public
replication data**, re-implements them in R, and extends them with (i)
an attrition analysis with Lee bounds, (ii) a comparison of the full
employment distributions, and (iii) a plain-language discussion of what
the evidence does and does not tell a program funder.

The headline estimates are reported at the start of Section 5; the
discussion of what they do and do not show is in Section 8.

# 2. Design

Applicants were scored; a group of comparable semi-finalists was entered
into a **stratified lottery** for the grant. Randomization was
stratified by region, whether the applicant already ran a firm
(“existing”) or planned a new one, and gender. Everything below uses
only the **experimental sample** (lottery participants), and analyses
new and existing firms separately, as the paper does.

Survey waves are labelled by years since the application: baseline (year
0), first follow-up (~year 1), second (~year 2), third (~year 3), and a
long-run fourth follow-up (~year 5).

# 3. Data and variable construction

The code below rebuilds the outcome variables from the survey files
following the authors’ Stata do-files (`MainAnalysis_AERreplication.do`,
`Round4replication.do`). See `data/raw/README.md` for which files are
needed.

**A note on variable names.** The do-files rely on Stata’s variable
abbreviation: `h_oper` is `h_operatesbusiness` in the public files, and
`phone_emp` is `phone_employees`. Both are short proxy or phone reports
collected for people who did not complete a full interview, and both are
used below exactly as the authors use them.

``` r
# Stata-style conditional assignment that is NA-safe.
# set_if:  "replace x = val if cond"               (overwrites existing values)
# fill_if: "replace x = val if x == . & cond"      (only fills missing values)
set_if <- function(x, cond, val) {
  val <- rep_len(val, length(x))
  i <- !is.na(cond) & cond
  x[i] <- val[i]
  x
}
fill_if <- function(x, cond, val) {
  val <- rep_len(val, length(x))
  i <- is.na(x) & !is.na(cond) & cond
  x[i] <- val[i]
  x
}

# Total employment = owner + wage/salary workers + casual/daily workers, with the
# authors' fallbacks when the components are missing.
total_emp <- function(op, wage, casual, alt_count, a4) {
  te <- op + wage + casual
  te <- set_if(te, op == 0, 0)
  te <- fill_if(te, alt_count < 998 & op == 1, alt_count + 1)
  te <- fill_if(te, a4 < 998, a4)
  te
}

read_raw <- function(f) {
  read_dta(here("data", "raw", f), encoding = 'latin1') |>
    zap_labels() |>
    mutate(uid = as.numeric(uid))
}
```

``` r
base  <- read_raw("BaselineandFirstFollowup.dta")
r2    <- read_raw("SecondFollowup.dta")
r3    <- read_raw("ThirdFollowup.dta")
extra <- read_raw("ExtraVarsNeeded.dta")
r4    <- read_raw("NigeriaYouWinR4public.dta") |>
  select(uid, sc, operate, A3, A4, EF3_1, EF3_2, EF3_5, phone_operate, phone_employees) |>
  rename_with(~ paste0("f_", .x), -uid)

dat <- base |>
  left_join(r2, by = "uid") |>
  left_join(r3, by = "uid") |>
  left_join(extra, by = "uid") |>
  left_join(r4, by = "uid")
```

``` r
# ---- Wave 1 (first follow-up, year 1) ----
op1 <- ifelse(is.na(dat$m_q1), NA_real_, as.numeric(dat$m_q1 == 1))
op1 <- fill_if(op1, dat$m_a3 == 1, 1)
op1 <- fill_if(op1, dat$m_a3 == 2, 0)
op1 <- set_if(op1, dat$h_operatesbusiness == "YES", 1)             # h_oper in the do-file
op1 <- set_if(op1, dat$h_operatesbusiness %in% c("NO", "NONE"), 0)
w1  <- set_if(dat$m_d3ia_current_1, dat$m_d3ia_current_1 >= 998, NA_real_)
w1  <- set_if(w1, op1 == 0, 0)
c1  <- set_if(dat$m_d3ib_current_1, dat$m_d3ib_current_1 %in% c(999, 9998, 9999, 9988), NA_real_)
c1  <- set_if(c1, op1 == 0, 0)
c1  <- set_if(c1, c1 %in% c(5000, 45000), NA_real_)   # two entries where wages were typed as headcount
dat$op_1  <- op1
dat$emp_1 <- total_emp(op1, w1, c1, dat$m_d3ie, dat$m_a4)

# ---- Wave 2 (year 2) ----
op2 <- ifelse(is.na(dat$s_sc), NA_real_, as.numeric(dat$s_sc == 1))
op2 <- fill_if(op2, dat$s_operate == 1, 1)
op2 <- fill_if(op2, dat$s_operate == 2, 0)
op2 <- fill_if(op2, dat$s_a3 == 1, 1)
op2 <- fill_if(op2, dat$s_a3 == 2, 0)
# The > 100 rule is round-2 only in the authors' do-file ("two cases where they recorded
# wages as numbers employed": 20,000 and 60,000). No other wave has a wage count above 100
# once 998/999 are removed, so applying it everywhere would change nothing.
w2  <- set_if(dat$s_ef3_1, dat$s_ef3_1 > 100, NA_real_)
w2  <- set_if(w2, op2 == 0, 0)
c2  <- set_if(dat$s_ef3_2, op2 == 0, 0)
dat$op_2  <- op2
dat$emp_2 <- total_emp(op2, w2, c2, dat$s_ef3_5, dat$s_a4)

# ---- Wave 3 (year 3) ----
op3 <- ifelse(is.na(dat$t_sc), NA_real_, as.numeric(dat$t_sc == 1))
op3 <- fill_if(op3, dat$t_operate == 1, 1)
op3 <- fill_if(op3, dat$t_operate == 2, 0)
op3 <- fill_if(op3, dat$t_a3 == 1, 1)
op3 <- fill_if(op3, dat$t_a3 == 2, 0)
w3  <- set_if(dat$t_ef3_1, dat$t_ef3_1 %in% c(998, 999), NA_real_)
w3  <- set_if(w3, op3 == 0, 0)
c3  <- set_if(dat$t_ef3_2, dat$t_ef3_2 == 999, 0)
c3  <- set_if(c3, op3 == 0, 0)
dat$op_3  <- op3
dat$emp_3 <- total_emp(op3, w3, c3, dat$t_ef3_5, dat$t_a4)

# ---- Wave 5 (fourth follow-up, year ~5) ----
op5 <- ifelse(is.na(dat$f_sc), NA_real_, as.numeric(dat$f_sc == 1))
op5 <- fill_if(op5, dat$f_operate == 1, 1)
op5 <- fill_if(op5, dat$f_operate == 2, 0)
op5 <- fill_if(op5, dat$f_A3 == 1, 1)
op5 <- fill_if(op5, dat$f_A3 == 2, 0)
op5 <- fill_if(op5, trimws(dat$f_phone_operate) == "No", 0)
op5 <- fill_if(op5, trimws(dat$f_phone_operate) == "Yes", 1)
w5  <- set_if(dat$f_EF3_1, dat$f_EF3_1 %in% c(998, 999), NA_real_)
w5  <- set_if(w5, op5 == 0, 0)
c5  <- set_if(dat$f_EF3_2, dat$f_EF3_2 == 999, 0)
c5  <- set_if(c5, op5 == 0, 0)
emp5 <- total_emp(op5, w5, c5, dat$f_EF3_5, dat$f_A4)
# Phone reports of employment (phone_emp in the do-file) come last, as in the paper. The
# checks confirm they hold no 998/999 codes, never contradict op_5 == 0, and only fill gaps.
has_phone <- !is.na(dat$f_phone_employees)
stopifnot(all(dat$f_phone_employees[has_phone] < 998),
          all(op5[has_phone] == 1),
          all(is.na(emp5[has_phone])))
emp5 <- set_if(emp5, has_phone, dat$f_phone_employees)
dat$op_5  <- op5
dat$emp_5 <- emp5

# ---- Baseline (existing-firm applicants only): workers reported at application ----
tw <- dat$workers_with_no_qualifications + dat$workers_with_primary_education +
  dat$workers_with_secondary_education + dat$workers_with_tertiary_education
dat$emp_0 <- ifelse(dat$existing == 1, pmin(tw, 100), NA_real_)

# ---- 10+ worker indicators and strata ----
for (w in c(0, 1, 2, 3, 5)) {
  e <- dat[[paste0("emp_", w)]]
  dat[[paste0("ten_", w)]] <- as.numeric(e >= 10)
}

dat <- dat |>
  mutate(
    female = as.integer(sex == "Female"),
    strata = ifelse(experimentalsample %in% 1,
                    as.integer(factor(paste(region, existing, female))),
                    NA_integer_)
  )

rct <- dat |> filter(experimentalsample %in% 1)

# region and sex are stored as text, so zap_labels() cannot recode them. Check the strata
# against the paper: 6 regions x existing x female, and the Table 1 arm sizes.
stopifnot(
  n_distinct(rct$region) == 6, all(rct$region != ""),
  all(rct$sex %in% c("Female", "Male")),
  n_distinct(rct$strata) == 24,
  identical(as.integer(table(rct$existing, rct$assigntreat)), c(849L, 263L, 451L, 278L))
)
```

``` r
rct |>
  count(group = ifelse(existing == 1, "Existing firms", "New firms"),
        arm = ifelse(assigntreat == 1, "Winners (treated)", "Non-winners (control)")) |>
  pivot_wider(names_from = arm, values_from = n) |>
  kable(caption = "Experimental sample by applicant type and arm")
```

| group          | Non-winners (control) | Winners (treated) |
|:---------------|----------------------:|------------------:|
| Existing firms |                   263 |               278 |
| New firms      |                   849 |               451 |

Experimental sample by applicant type and arm

**A note on baseline measurement.** New-firm applicants have no firm at
baseline, so there is no baseline outcome for them. For existing-firm
applicants, the baseline headcount comes from the application (workers
by education level), while follow-up headcount counts the owner plus
employees. These are not identical measures, so baseline headcount is
used only to check balance between arms (Section 6), never to measure
change over time.

# 4. Specification

For each applicant type (new / existing), survey wave
$k \in \{1, 2, 3, 5\}$ and outcome $Y$:

$$Y_{ik} = \alpha_k + \beta_k \, Treat_i + \gamma_{s(i)} + \varepsilon_{ik}$$

- $Treat_i$ = randomly assigned to receive the grant.
- $\gamma_{s(i)}$ = strata fixed effects (region × existing × female),
  matching the randomization.
- Heteroskedasticity-robust standard errors.
- $\beta_k$ is the intent-to-treat effect of winning at wave $k$.
  Because assignment is random, no instruments or additional controls
  are needed for a causal reading.

Outcomes: operates a firm; total employment (owner + workers); has 10 or
more workers.

# 5. Main results

``` r
run_itt <- function(data, outcome) {
  d <- data[!is.na(data[[outcome]]), ]
  m <- feols(as.formula(paste(outcome, "~ assigntreat | strata")), data = d, vcov = "hetero")
  ct <- coeftable(m)
  tibble(
    beta = ct["assigntreat", "Estimate"],
    se = ct["assigntreat", "Std. Error"],
    p = ct["assigntreat", "Pr(>|t|)"],
    n = nobs(m),
    control_mean = mean(d[[outcome]][d$assigntreat == 0])
  )
}

grid <- expand_grid(existing = c(0, 1), wave = c(1, 2, 3, 5), outcome = c("op", "emp", "ten"))

results <- grid |>
  mutate(res = pmap(list(existing, wave, outcome),
                    \(e, w, o) run_itt(filter(rct, existing == e), paste0(o, "_", w)))) |>
  unnest(res) |>
  mutate(group = ifelse(existing == 1, "Existing-firm applicants", "New-firm applicants"),
         lo = beta - 1.96 * se, hi = beta + 1.96 * se)

# Helper used by the inline numbers in the summary and discussion
get_b <- function(e, w, o) {
  results |> filter(existing == e, wave == w, outcome == o) |> pull(beta)
}

# "x points (95% CI a to b)" and p-values for the text
pts <- function(e, w, o) {
  r <- results |> filter(existing == e, wave == w, outcome == o)
  sprintf("%.1f points (95%% CI %.1f to %.1f)", 100 * r$beta, 100 * r$lo, 100 * r$hi)
}
ctrl <- function(e, w, o) {
  sprintf("%.1f%%", 100 * (results |> filter(existing == e, wave == w, outcome == o) |> pull(control_mean)))
}
fmt_p <- function(p) ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p))
get_p <- function(e, w, o) fmt_p(results |> filter(existing == e, wave == w, outcome == o) |> pull(p))
```

``` r
results |>
  mutate(outcome = recode(outcome, op = "Operates a firm", emp = "Total workers", ten = "10+ workers")) |>
  select(group, wave, outcome, beta, se, control_mean, n) |>
  arrange(group, outcome, wave) |>
  kable(digits = 3, col.names = c("Group", "Year", "Outcome", "Effect of winning", "Robust SE", "Control mean", "N"),
        caption = "Intent-to-treat effects by survey wave")
```

| Group | Year | Outcome | Effect of winning | Robust SE | Control mean | N |
|:---|---:|:---|---:|---:|---:|---:|
| Existing-firm applicants | 1 | 10+ workers | 0.057 | 0.041 | 0.212 | 421 |
| Existing-firm applicants | 2 | 10+ workers | 0.215 | 0.041 | 0.231 | 499 |
| Existing-firm applicants | 3 | 10+ workers | 0.208 | 0.040 | 0.170 | 460 |
| Existing-firm applicants | 5 | 10+ workers | 0.131 | 0.038 | 0.154 | 461 |
| Existing-firm applicants | 1 | Operates a firm | 0.083 | 0.027 | 0.871 | 431 |
| Existing-firm applicants | 2 | Operates a firm | 0.130 | 0.025 | 0.844 | 504 |
| Existing-firm applicants | 3 | Operates a firm | 0.195 | 0.031 | 0.759 | 476 |
| Existing-firm applicants | 5 | Operates a firm | 0.095 | 0.036 | 0.761 | 486 |
| Existing-firm applicants | 1 | Total workers | 1.512 | 0.794 | 6.852 | 421 |
| Existing-firm applicants | 2 | Total workers | 2.556 | 1.386 | 8.134 | 499 |
| Existing-firm applicants | 3 | Total workers | 4.425 | 0.672 | 5.571 | 460 |
| Existing-firm applicants | 5 | Total workers | 3.035 | 0.755 | 5.206 | 461 |
| New-firm applicants | 1 | 10+ workers | 0.024 | 0.020 | 0.083 | 987 |
| New-firm applicants | 2 | 10+ workers | 0.288 | 0.026 | 0.088 | 1159 |
| New-firm applicants | 3 | 10+ workers | 0.229 | 0.028 | 0.114 | 1044 |
| New-firm applicants | 5 | 10+ workers | 0.111 | 0.024 | 0.117 | 1125 |
| New-firm applicants | 1 | Operates a firm | 0.215 | 0.029 | 0.550 | 1021 |
| New-firm applicants | 2 | Operates a firm | 0.359 | 0.023 | 0.569 | 1181 |
| New-firm applicants | 3 | Operates a firm | 0.373 | 0.024 | 0.540 | 1085 |
| New-firm applicants | 5 | Operates a firm | 0.242 | 0.028 | 0.529 | 1198 |
| New-firm applicants | 1 | Total workers | 1.426 | 0.732 | 3.618 | 987 |
| New-firm applicants | 2 | Total workers | 6.012 | 0.412 | 3.305 | 1159 |
| New-firm applicants | 3 | Total workers | 5.227 | 0.469 | 3.773 | 1044 |
| New-firm applicants | 5 | Total workers | 2.609 | 0.458 | 3.810 | 1125 |

Intent-to-treat effects by survey wave

**Headline findings** (intent-to-treat effects of winning, experimental
sample):

- **New-firm applicants:** winning raised the share operating a firm
  with 10+ workers by **28.8 points (95% CI 23.7 to 34.0)** at year 2,
  from a control mean of 8.8%, and by **22.9 points (95% CI 17.5 to
  28.4)** at year 3. By year 5 the effect was **11.1 points (95% CI 6.4
  to 15.9)**.
- **Existing-firm applicants:** the 10+ worker effect was **21.5 points
  (95% CI 13.4 to 29.5)** at year 2, from a control mean of 23.1%;
  **20.8 points (95% CI 13.0 to 28.7)** at year 3; and **13.1 points
  (95% CI 5.6 to 20.5)** at year 5.
- **Year 1 is not statistically clear for 10+ workers:** p = 0.229 for
  new firms and p = 0.159 for existing firms. That survey came an
  average of 5 to 6 months after winners received their first payment
  (McKenzie 2017, p. 2288).
- **Firm survival and operation:** at year 3, winners were **37.3 points
  (95% CI 32.6 to 42.0)** more likely to be operating a firm among
  new-firm applicants (control mean 54.0%) and **19.5 points (95% CI
  13.3 to 25.6)** among existing-firm applicants (control mean 75.9%).
- **Attrition:** see Section 7 for response-rate gaps and Lee bounds on
  these estimates.

## Check against the published tables

``` r
# Published ITTs, control means and sample sizes: McKenzie (2017), Tables 2, 3 and 7.
paper <- tribble(
  ~existing, ~wave, ~outcome, ~paper_beta, ~paper_mean, ~paper_n,
  0, 1, "op",  0.215, 0.550, 1021,   1, 1, "op",  0.083, 0.871, 432,
  0, 2, "op",  0.359, 0.569, 1181,   1, 2, "op",  0.130, 0.844, 505,
  0, 3, "op",  0.373, 0.540, 1085,   1, 3, "op",  0.195, 0.759, 477,
  0, 5, "op",  0.241, 0.529, 1198,   1, 5, "op",  0.095, 0.761, 487,
  0, 1, "emp", 1.426, 3.618,  987,   1, 1, "emp", 1.512, 6.852, 422,
  0, 2, "emp", 6.012, 3.305, 1159,   1, 2, "emp", 2.556, 8.134, 500,
  0, 3, "emp", 5.227, 3.773, 1044,   1, 3, "emp", 4.425, 5.571, 461,
  0, 5, "emp", 2.596, 3.810, 1125,   1, 5, "emp", 2.997, 5.206, 462,
  0, 1, "ten", 0.024, 0.083,  987,   1, 1, "ten", 0.057, 0.212, 422,
  0, 2, "ten", 0.288, 0.088, 1159,   1, 2, "ten", 0.215, 0.231, 500,
  0, 3, "ten", 0.229, 0.114, 1044,   1, 3, "ten", 0.208, 0.170, 461,
  0, 5, "ten", 0.111, 0.117, 1125,   1, 5, "ten", 0.127, 0.154, 462
)

check <- results |>
  left_join(paper, by = c("existing", "wave", "outcome")) |>
  mutate(gap = beta - paper_beta)

check |>
  mutate(outcome = recode(outcome, op = "Operates a firm", emp = "Total workers", ten = "10+ workers")) |>
  arrange(group, outcome, wave) |>
  select(group, wave, outcome, beta, paper_beta, control_mean, paper_mean, n, paper_n) |>
  kable(digits = 3, col.names = c("Group", "Year", "Outcome", "Effect", "Effect (paper)", "Control mean",
                                  "Control mean (paper)", "N", "N (paper)"),
        caption = "Replicated estimates against McKenzie (2017), Tables 2, 3 and 7")
```

| Group | Year | Outcome | Effect | Effect (paper) | Control mean | Control mean (paper) | N | N (paper) |
|:---|---:|:---|---:|---:|---:|---:|---:|---:|
| Existing-firm applicants | 1 | 10+ workers | 0.057 | 0.057 | 0.212 | 0.212 | 421 | 422 |
| Existing-firm applicants | 2 | 10+ workers | 0.215 | 0.215 | 0.231 | 0.231 | 499 | 500 |
| Existing-firm applicants | 3 | 10+ workers | 0.208 | 0.208 | 0.170 | 0.170 | 460 | 461 |
| Existing-firm applicants | 5 | 10+ workers | 0.131 | 0.127 | 0.154 | 0.154 | 461 | 462 |
| Existing-firm applicants | 1 | Operates a firm | 0.083 | 0.083 | 0.871 | 0.871 | 431 | 432 |
| Existing-firm applicants | 2 | Operates a firm | 0.130 | 0.130 | 0.844 | 0.844 | 504 | 505 |
| Existing-firm applicants | 3 | Operates a firm | 0.195 | 0.195 | 0.759 | 0.759 | 476 | 477 |
| Existing-firm applicants | 5 | Operates a firm | 0.095 | 0.095 | 0.761 | 0.761 | 486 | 487 |
| Existing-firm applicants | 1 | Total workers | 1.512 | 1.512 | 6.852 | 6.852 | 421 | 422 |
| Existing-firm applicants | 2 | Total workers | 2.556 | 2.556 | 8.134 | 8.134 | 499 | 500 |
| Existing-firm applicants | 3 | Total workers | 4.425 | 4.425 | 5.571 | 5.571 | 460 | 461 |
| Existing-firm applicants | 5 | Total workers | 3.035 | 2.997 | 5.206 | 5.206 | 461 | 462 |
| New-firm applicants | 1 | 10+ workers | 0.024 | 0.024 | 0.083 | 0.083 | 987 | 987 |
| New-firm applicants | 2 | 10+ workers | 0.288 | 0.288 | 0.088 | 0.088 | 1159 | 1159 |
| New-firm applicants | 3 | 10+ workers | 0.229 | 0.229 | 0.114 | 0.114 | 1044 | 1044 |
| New-firm applicants | 5 | 10+ workers | 0.111 | 0.111 | 0.117 | 0.117 | 1125 | 1125 |
| New-firm applicants | 1 | Operates a firm | 0.215 | 0.215 | 0.550 | 0.550 | 1021 | 1021 |
| New-firm applicants | 2 | Operates a firm | 0.359 | 0.359 | 0.569 | 0.569 | 1181 | 1181 |
| New-firm applicants | 3 | Operates a firm | 0.373 | 0.373 | 0.540 | 0.540 | 1085 | 1085 |
| New-firm applicants | 5 | Operates a firm | 0.242 | 0.241 | 0.529 | 0.529 | 1198 | 1198 |
| New-firm applicants | 1 | Total workers | 1.426 | 1.426 | 3.618 | 3.618 | 987 | 987 |
| New-firm applicants | 2 | Total workers | 6.012 | 6.012 | 3.305 | 3.305 | 1159 | 1159 |
| New-firm applicants | 3 | Total workers | 5.227 | 5.227 | 3.773 | 3.773 | 1044 | 1044 |
| New-firm applicants | 5 | Total workers | 2.609 | 2.596 | 3.810 | 3.810 | 1125 | 1125 |

Replicated estimates against McKenzie (2017), Tables 2, 3 and 7

Sample sizes and control means match the paper. Existing-firm N is one
lower here because `fixest` drops a stratum with a single applicant,
which Stata’s `areg` counts; the estimate is unaffected. Years 1 to 3
match to rounding. The year-5 effects differ by at most 0.4 percentage
points and 0.04 workers, because the authors’ round-4 do-file builds the
strata from the raw `female` column while their main do-file builds them
from `sex`, and the two disagree for 15 lottery applicants. We use `sex`
in every wave so that the strata do not change between years.

## Do the effects fade?

The wave-by-wave estimates fall by year 5. To test the decline, we stack
two waves, interact treatment and strata with the wave, and cluster by
applicant, since the same people appear twice. The interaction is the
change in the effect. The last two columns repeat the test for
applicants observed in both waves, so that the two years compare the
same people.

``` r
fade_test <- function(e, from, same_people = FALSE) {
  d <- rct |>
    filter(existing == e) |>
    select(uid, assigntreat, strata, early = all_of(paste0("ten_", from)), late = ten_5) |>
    pivot_longer(c(early, late), names_to = "when", values_to = "y") |>
    filter(!is.na(y)) |>
    mutate(late = as.numeric(when == "late"), treat_late = assigntreat * late)
  if (same_people) d <- d |> group_by(uid) |> filter(n() == 2) |> ungroup()
  ct <- coeftable(feols(y ~ assigntreat + treat_late | strata^late, data = d, cluster = ~uid))["treat_late", ]
  tibble(change = ct[["Estimate"]], se = ct[["Std. Error"]], p = ct[["Pr(>|t|)"]])
}

fade <- expand_grid(existing = c(0, 1), from = c(2, 3)) |>
  mutate(all = map2(existing, from, fade_test),
         same = map2(existing, from, \(e, f) fade_test(e, f, same_people = TRUE))) |>
  unnest(c(all, same), names_sep = "_") |>
  mutate(lo = all_change - 1.96 * all_se, hi = all_change + 1.96 * all_se,
         group = ifelse(existing == 1, "Existing-firm applicants", "New-firm applicants"))

fade |>
  select(group, from, all_change, lo, hi, all_p, same_change, same_p) |>
  kable(digits = 3, col.names = c("Group", "From year", "Change by year 5", "95% CI low", "95% CI high", "p",
                                  "Change, same respondents", "p, same respondents"),
        caption = "Change in the effect on P(10+ workers) between an earlier wave and year 5")
```

| Group | From year | Change by year 5 | 95% CI low | 95% CI high | p | Change, same respondents | p, same respondents |
|:---|---:|---:|---:|---:|---:|---:|---:|
| New-firm applicants | 2 | -0.177 | -0.241 | -0.112 | 0.000 | -0.166 | 0.000 |
| New-firm applicants | 3 | -0.118 | -0.182 | -0.054 | 0.000 | -0.120 | 0.000 |
| Existing-firm applicants | 2 | -0.084 | -0.179 | 0.011 | 0.084 | -0.103 | 0.040 |
| Existing-firm applicants | 3 | -0.078 | -0.170 | 0.014 | 0.099 | -0.074 | 0.128 |

Change in the effect on P(10+ workers) between an earlier wave and year
5

``` r
# sign = -1 reports a decline as a positive number
fade_txt <- function(e, f, sign = 1) {
  r <- filter(fade, existing == e, from == f)
  ci <- sort(sign * c(r$lo, r$hi))
  sprintf("%.1f points (95%% CI %.1f to %.1f, %s)", 100 * sign * r$all_change, 100 * ci[1], 100 * ci[2], fmt_p(r$all_p))
}
```

For new firms, the effect on 10+ workers fell by 11.8 points (95% CI 5.4
to 18.2, p \< 0.001) between years 3 and 5. For existing firms the fall
was 7.8 points (95% CI -1.4 to 17.0, p = 0.099), so that decline is
suggestive but not statistically clear at the 5% level.

## Where in the distribution

The estimates are plotted next to their Lee bounds in Section 7. The
figure below shows where in the firm-size distribution the effect sits.
The Kolmogorov-Smirnov (KS) statistic is the largest vertical gap
between the two distributions; its p-value comes from re-drawing winner
status within strata, as the lottery did.

``` r
# Empirical CDF of total employment by arm, evaluated at 0-30 workers.
cdf <- expand_grid(existing = c(0, 1), wave = c(1, 2, 3, 5), assigntreat = c(0, 1)) |>
  mutate(res = pmap(list(existing, wave, assigntreat), \(e, w, a) {
    y <- rct[[paste0("emp_", w)]][rct$existing == e & rct$assigntreat == a]
    y <- y[!is.na(y)]
    tibble(workers = 0:30, share = ecdf(y)(0:30), n = length(y))
  })) |>
  unnest(res)

# Two-sided KS distance with a stratified permutation p-value. worst_cross is the
# largest amount by which the winners' CDF ever rises above the control CDF:
# zero means the winners' distribution dominates everywhere in the sample.
n_perms <- 1999
ks_perm <- function(y, treat, strata, reps = n_perms) {
  keep <- !is.na(y)
  y <- y[keep]; treat <- treat[keep]; strata <- strata[keep]
  idx <- match(y, sort(unique(y)))
  gap <- function(t) {
    cumsum(tabulate(idx[t == 0], max(idx))) / sum(t == 0) -
      cumsum(tabulate(idx[t == 1], max(idx))) / sum(t == 1)
  }
  # Reshuffle winner status within each stratum; arm sizes stay fixed in every stratum.
  # (sample.int, because sample(x) misreads a stratum with a single applicant.)
  shuffle <- function(z) z[sample.int(length(z))]
  d_perm <- replicate(reps, max(abs(gap(ave(treat, strata, FUN = shuffle)))))
  obs <- gap(treat)
  tibble(D = max(abs(obs)), worst_cross = max(0, -obs),
         p_perm = (1 + sum(d_perm >= max(abs(obs)) - 1e-12)) / (reps + 1), n = length(y))
}

set.seed(2017)
ks <- expand_grid(existing = c(0, 1), wave = c(1, 2, 3, 5)) |>
  mutate(res = map2(existing, wave, \(e, w) {
    d <- filter(rct, existing == e)
    ks_perm(d[[paste0("emp_", w)]], d$assigntreat, d$strata)
  })) |>
  unnest(res)

ks |>
  mutate(group = ifelse(existing == 1, "Existing firms", "New firms")) |>
  select(group, wave, D, p_perm, worst_cross, n) |>
  kable(digits = 4, col.names = c("Group", "Year", "KS distance", "Permutation p", "Largest reversal", "N"),
        caption = "Winner vs. non-winner employment distributions")
```

| Group          | Year | KS distance | Permutation p | Largest reversal |    N |
|:---------------|-----:|------------:|--------------:|-----------------:|-----:|
| New firms      |    1 |      0.2382 |        0.0005 |           0.0036 |  987 |
| New firms      |    2 |      0.5637 |        0.0005 |           0.0013 | 1159 |
| New firms      |    3 |      0.4667 |        0.0005 |           0.0000 | 1044 |
| New firms      |    5 |      0.2852 |        0.0005 |           0.0057 | 1125 |
| Existing firms |    1 |      0.1813 |        0.0015 |           0.0216 |  422 |
| Existing firms |    2 |      0.3845 |        0.0005 |           0.0126 |  500 |
| Existing firms |    3 |      0.3312 |        0.0005 |           0.0000 |  461 |
| Existing firms |    5 |      0.2261 |        0.0005 |           0.0000 |  462 |

Winner vs. non-winner employment distributions

<div class="figure">

<img src="output/figures/fig-cdf-employment.png" alt="Employment distributions by arm and survey wave" width="100%" />
<p class="caption">

Employment distributions by arm and survey wave
</p>

</div>

# 6. Baseline balance

If the lottery worked, winners and non-winners should look alike before
the grant. We can check this for existing-firm applicants, who reported
a headcount at application. This is the wave-0 difference from a
regression with the same strata fixed effects as the main results; it is
plotted beside the response rates in Section 7.

``` r
existing_rct <- filter(rct, existing == 1)
balance <- bind_rows(
  run_itt(existing_rct, "emp_0") |> mutate(outcome = "Baseline workers (truncated at 100)", var = "emp_0"),
  run_itt(existing_rct, "ten_0") |> mutate(outcome = "Baseline: 10+ workers", var = "ten_0")
)

balance |>
  select(outcome, beta, se, control_mean, n) |>
  kable(digits = 3, col.names = c("Outcome", "Winner - non-winner", "Robust SE", "Control mean", "N")) # nolint: line_length_linter.
```

| Outcome | Winner - non-winner | Robust SE | Control mean | N |
|:---|---:|---:|---:|---:|
| Baseline workers (truncated at 100) | -0.30 | 0.785 | 7.731 | 443 |
| Baseline: 10+ workers | -0.03 | 0.041 | 0.269 | 443 |

``` r
# Same differences in control-group standard deviations, so the two outcomes share an axis.
balance <- balance |>
  mutate(control_sd = map_dbl(var, \(v) sd(existing_rct[[v]][existing_rct$assigntreat == 0], na.rm = TRUE)),
         beta_sd = beta / control_sd,
         lo_sd = (beta - 1.96 * se) / control_sd,
         hi_sd = (beta + 1.96 * se) / control_sd)
```

# 7. Attrition

A standard worry with long panels is that people who lose the lottery
stop answering surveys, so the surviving comparison group is no longer
comparable. We check this two ways.

``` r
resp <- map_dfr(c(1, 2, 3, 5), \(w) {
  rct |>
    group_by(assigntreat) |>
    summarise(wave = w, response = mean(!is.na(.data[[paste0("emp_", w)]])), .groups = "drop") # nolint: line_length_linter.
}) |>
  pivot_wider(names_from = assigntreat, values_from = response, names_prefix = "arm_") |>
  mutate(gap_pp = 100 * (arm_1 - arm_0))

resp |>
  kable(digits = 3, col.names = c("Year", "Non-winners responding", "Winners responding", "Gap (pp)"), # nolint: line_length_linter. # nolint: line_length_linter.
        caption = "Share with an employment measure, by arm")
```

| Year | Non-winners responding | Winners responding | Gap (pp) |
|-----:|-----------------------:|-------------------:|---------:|
|    1 |                  0.735 |              0.812 |    7.736 |
|    2 |                  0.886 |              0.925 |    3.876 |
|    3 |                  0.784 |              0.868 |    8.414 |
|    5 |                  0.851 |              0.879 |    2.857 |

Share with an employment measure, by arm

The Lee bounds below are computed separately by applicant type, so the
same gaps are also shown that way:

``` r
resp_by_type <- expand_grid(existing = c(0, 1), wave = c(1, 2, 3, 5)) |>
  mutate(res = map2(existing, wave, \(e, w) {
    d <- filter(rct, existing == e)
    answered <- !is.na(d[[paste0("emp_", w)]])
    tibble(arm_0 = mean(answered[d$assigntreat == 0]), arm_1 = mean(answered[d$assigntreat == 1]))
  })) |>
  unnest(res) |>
  mutate(gap_pp = 100 * (arm_1 - arm_0))

# Helper used by the inline numbers below
get_gap <- function(e, w) {
  resp_by_type |> filter(existing == e, wave == w) |> pull(gap_pp)
}

resp_by_type |>
  mutate(group = ifelse(existing == 1, "Existing firms", "New firms")) |>
  select(group, wave, arm_0, arm_1, gap_pp) |>
  kable(digits = 3, col.names = c("Group", "Year", "Non-winners responding", "Winners responding", "Gap (pp)"),
        caption = "Share with an employment measure, by applicant type and arm")
```

| Group          | Year | Non-winners responding | Winners responding | Gap (pp) |
|:---------------|-----:|-----------------------:|-------------------:|---------:|
| New firms      |    1 |                  0.740 |              0.796 |    5.632 |
| New firms      |    2 |                  0.880 |              0.914 |    3.367 |
| New firms      |    3 |                  0.777 |              0.851 |    7.406 |
| New firms      |    5 |                  0.862 |              0.871 |    0.921 |
| Existing firms |    1 |                  0.719 |              0.838 |   11.950 |
| Existing firms |    2 |                  0.905 |              0.942 |    3.750 |
| Existing firms |    3 |                  0.806 |              0.896 |    8.960 |
| Existing firms |    5 |                  0.814 |              0.892 |    7.840 |

Share with an employment measure, by applicant type and arm

**Lee (2009) trimming bounds.** If winners respond more, we trim the
excess respondents from the winner group, once removing the highest
outcomes and once the lowest, to bound the effect for people who would
have responded regardless of treatment. We do this two ways. The
*pooled* version trims each arm as a whole. The *within-strata* version
trims separately inside each randomization stratum and averages the
results, weighting each stratum by its estimated number of
always-responders. It matches the strata fixed effects in the main
regressions and lets response gaps differ, even in sign, across strata.

``` r
# Mean of y after dropping a share p of the observations from the top or bottom.
# The cut can fall inside an observation, which then keeps partial weight: rounding down
# would mean no trimming at all in small strata. p = 0 returns the plain mean.
trimmed_mean <- function(y, p, drop = c("top", "bottom")) {
  drop <- match.arg(drop)
  y <- sort(y, decreasing = drop == "top")
  w <- pmin(1, pmax(0, seq_along(y) - p * length(y)))
  sum(w * y) / sum(w)
}

lee_bounds <- function(y, treat) {
  resp <- !is.na(y)
  qT <- mean(resp[treat == 1]); qC <- mean(resp[treat == 0])
  yT <- y[treat == 1 & resp]; yC <- y[treat == 0 & resp]
  if (!length(yT) || !length(yC)) return(c(lower = NA_real_, upper = NA_real_))
  pT <- max(0, (qT - qC) / qT)   # share of winners to trim
  pC <- max(0, (qC - qT) / qC)   # share of controls to trim; at most one is positive
  c(lower = trimmed_mean(yT, pT, "top") - trimmed_mean(yC, pC, "bottom"),
    upper = trimmed_mean(yT, pT, "bottom") - trimmed_mean(yC, pC, "top"))
}

lee_strata <- function(y, treat, cell) {
  parts <- lapply(split(seq_along(y), cell), \(i) {
    q <- min(tapply(!is.na(y[i]), treat[i], mean))
    c(lee_bounds(y[i], treat[i]), weight = length(i) * q)
  })
  parts <- do.call(rbind, parts)
  parts <- parts[!is.na(parts[, "lower"]), , drop = FALSE]
  colSums(parts[, c("lower", "upper"), drop = FALSE] * parts[, "weight"]) / sum(parts[, "weight"])
}

# Strata with fewer than 5 applicants in either arm are merged into one cell, by applicant type.
rct <- rct |>
  group_by(strata) |>
  mutate(small = min(sum(assigntreat == 1), sum(assigntreat == 0)) < 5) |>
  ungroup() |>
  mutate(lee_cell = ifelse(small, paste("small strata, existing =", existing), as.character(strata)))

# Imbens-Manski (2004) 95% interval for the effect, with bootstrap SEs for each bound
# (applicants resampled within stratum and arm).
im_interval <- function(b, boot) {
  se <- apply(boot, 1, sd)
  width <- diff(b)
  crit <- uniroot(\(c) pnorm(c + width / max(se)) - pnorm(-c) - 0.95, c(1, 3))$root
  c(ci_lo = unname(b["lower"] - crit * se["lower"]), ci_hi = unname(b["upper"] + crit * se["upper"]))
}

n_boot <- 499
set.seed(2017)
lee_all <- expand_grid(existing = c(0, 1), wave = c(1, 2, 3, 5)) |>
  mutate(b = map2(existing, wave, \(e, w) {
    d <- filter(rct, existing == e)
    y <- d[[paste0("ten_", w)]]; treat <- d$assigntreat
    est <- list(pooled = \(i) lee_bounds(y[i], treat[i]),
                strata = \(i) lee_strata(y[i], treat[i], d$lee_cell[i]))
    arms <- split(seq_along(y), list(d$lee_cell, treat), drop = TRUE)
    draws <- replicate(n_boot, unlist(lapply(arms, \(i) i[sample.int(length(i), replace = TRUE)])), simplify = FALSE)
    imap(est, \(f, version) {
      b <- f(seq_along(y))
      as_tibble(as.list(c(b, im_interval(b, sapply(draws, f))))) |> mutate(version = version)
    }) |> bind_rows()
  })) |>
  unnest(b) |>
  left_join(results |> filter(outcome == "ten") |> select(existing, wave, itt = beta),
            by = c("existing", "wave")) |>
  mutate(group = ifelse(existing == 1, "Existing firms", "New firms"))

# The within-strata bounds go in the figure, beside ITTs that also condition on strata.
lee <- filter(lee_all, version == "strata")

lee_all |>
  mutate(version = recode(version, pooled = "Pooled", strata = "Within strata"),
         excl = ifelse(lower > 0, "Yes", "No"), excl_ci = ifelse(ci_lo > 0, "Yes", "No")) |>
  arrange(existing, version, wave) |>
  select(group, version, wave, itt, lower, upper, excl, ci_lo, ci_hi, excl_ci) |>
  kable(digits = 3, col.names = c("Group", "Trimming", "Year", "ITT", "Lower bound", "Upper bound", "Bounds exclude 0",
                                  "95% CI low", "95% CI high", "CI excludes 0"),
        caption = "Effect on P(10+ workers): point estimate, Lee bounds, and Imbens-Manski intervals")
```

| Group | Trimming | Year | ITT | Lower bound | Upper bound | Bounds exclude 0 | 95% CI low | 95% CI high | CI excludes 0 |
|:---|:---|---:|---:|---:|---:|:---|---:|---:|:---|
| New firms | Pooled | 1 | 0.024 | -0.042 | 0.034 | No | -0.095 | 0.069 | No |
| New firms | Pooled | 2 | 0.288 | 0.269 | 0.307 | Yes | 0.221 | 0.351 | Yes |
| New firms | Pooled | 3 | 0.229 | 0.173 | 0.269 | Yes | 0.117 | 0.316 | Yes |
| New firms | Pooled | 5 | 0.111 | 0.106 | 0.117 | Yes | 0.056 | 0.164 | Yes |
| New firms | Within strata | 1 | 0.024 | -0.004 | 0.049 | No | -0.040 | 0.088 | No |
| New firms | Within strata | 2 | 0.288 | 0.254 | 0.310 | Yes | 0.207 | 0.355 | Yes |
| New firms | Within strata | 3 | 0.229 | 0.178 | 0.274 | Yes | 0.123 | 0.324 | Yes |
| New firms | Within strata | 5 | 0.111 | 0.080 | 0.131 | Yes | 0.036 | 0.175 | Yes |
| Existing firms | Pooled | 1 | 0.057 | -0.073 | 0.094 | No | -0.170 | 0.166 | No |
| Existing firms | Pooled | 2 | 0.215 | 0.193 | 0.234 | Yes | 0.121 | 0.304 | Yes |
| Existing firms | Pooled | 3 | 0.208 | 0.134 | 0.245 | Yes | 0.056 | 0.314 | Yes |
| Existing firms | Pooled | 5 | 0.131 | 0.059 | 0.155 | Yes | -0.018 | 0.221 | No |
| Existing firms | Within strata | 1 | 0.057 | -0.074 | 0.111 | No | -0.148 | 0.183 | No |
| Existing firms | Within strata | 2 | 0.215 | 0.182 | 0.256 | Yes | 0.110 | 0.326 | Yes |
| Existing firms | Within strata | 3 | 0.208 | 0.133 | 0.254 | Yes | 0.060 | 0.323 | Yes |
| Existing firms | Within strata | 5 | 0.131 | 0.050 | 0.175 | Yes | -0.023 | 0.242 | No |

Effect on P(10+ workers): point estimate, Lee bounds, and Imbens-Manski
intervals

From year 2 onward the bounds exclude zero for both applicant types,
whether trimmed pooled or within strata, so the effect survives even
under the most pessimistic assumption about who the extra
winner-respondents were. The within-strata bounds are mostly a little
wider: response gaps differ in sign across strata, and gaps in small
strata are noisy. In year 1 the bounds include zero in both versions.

The bounds are themselves estimates. Once sampling error is added, the
intervals still exclude zero in years 2 and 3 for both groups and in
year 5 for new firms. For existing firms in year 5 the interval includes
zero (-2.3 to 24.2 points), so that result does not survive worst-case
attrition once sampling error is counted.

Large response gaps are not confined to the early waves. For existing
firms the gap is largest in year 1 (11.9 points) but still 9.0 points in
year 3 and 7.8 in year 5; for new firms it is largest in year 3 (7.4
points).

``` r
# Aggregated estimates only (no applicant-level rows), so scripts/03_figures.R can
# redraw every figure without the raw data.
figure_inputs <- list(
  results = results, lee = select(lee, existing, wave, lower, upper),
  resp_by_type = resp_by_type, balance = balance, cdf = cdf, ks = ks,
  n = list(new = sum(rct$existing == 0), existing = sum(rct$existing == 1),
           perms = n_perms)
)
saveRDS(figure_inputs, here("output", "estimates", "figure_inputs.rds"))
```

<div class="figure">

<img src="output/figures/fig-itt-levels-bounds.png" alt="Levels, intent-to-treat effects and Lee bounds for 10+ workers" width="100%" />
<p class="caption">

Levels, intent-to-treat effects and Lee bounds for 10+ workers
</p>

</div>

<div class="figure">

<img src="output/figures/fig-credibility-waves.png" alt="Baseline balance and survey response by arm" width="100%" />
<p class="caption">

Baseline balance and survey response by arm
</p>

</div>

# 8. What this means for a program funder

**What the evidence supports.** A one-time grant, awarded by lottery to
comparable applicants, caused a large increase in firm survival,
employment and the share of firms reaching 10+ workers. The gains are
clearest in years 2 and 3. At year 3, winning raised the share with 10+
workers by 22.9 points (95% CI 17.5 to 28.4) for new firms, against a
control mean of 11.4%, and by 20.8 points (95% CI 13.0 to 28.7) for
existing firms, against 17.0% (both p \< 0.001). The year-1 effects on
10+ workers are not statistically clear. The randomized design lets us
attribute this to the grant rather than to who applied.

**What it does not tell us.**

- *Fading effects.* Between years 3 and 5 the effect on 10+ workers fell
  clearly for new firms, by 11.8 points (95% CI 5.4 to 18.2, p \<
  0.001), and less clearly for existing firms, by 7.8 points (95% CI
  -1.4 to 17.0, p = 0.099). Three things could produce this: control
  firms catching up, winners’ firms contracting, or a change in who
  answers the survey. Control means barely moved (11.4% to 11.7% for new
  firms, 17.0% to 15.4% for existing firms), which points away from
  catch-up. The decline is similar among people who answered in both
  years (-12.0 and -7.4 points), so changes in who responded are
  unlikely to explain most of it. They cannot be ruled out: people who
  answered twice are themselves a selected group. The year-5 survey also
  took place during Nigeria’s 2016 recession.
- *Bundle versus mechanism.* The treatment is money (plus the
  surrounding competition). It cannot separate cash from advice,
  networks or signalling, which is the question an accelerator operator
  usually most wants answered.
- *Self-reported outcomes.* Employment and firm status come from
  surveys, not audited accounts. Profit and sales are noisier still.
- *Displacement and context.* Jobs created by winners may partly
  displace jobs elsewhere, and a Nigerian national competition is not a
  regional U.S. accelerator.

# 9. Adapting this to an Economic Development Corporation

The same workflow carries over to an EDC with access to participants’
financial statements, provided the program builds the comparison group
in from the start.

| Need | Why it matters |
|----|----|
| A **baseline** snapshot of every applicant (revenue, margin, headcount) taken *before* the program | Enables difference-in-differences designs and a real pre-trend test |
| A **comparison group** from a lottery, a waitlist / next cohort, or applicants just below an admission score cutoff | Without one, before/after changes cannot be attributed to the program |
| **Contact details and consent** at application, with the same follow-up for everyone | Limits the differential attrition checked in Section 7 |
| **P&L fields** collected on one consistent definition across waves | Avoids the baseline/follow-up mismatch noted in Section 3 |
| A **cost per participant** | Turns effects into cost per job created or revenue gained |

Cost per participant, or even cost per job, is not a measure of policy
value on its own. A full accounting would also net out deadweight loss
(growth that would have happened without the program), count local
spillovers and displacement (jobs gained at, or taken from, other local
firms), and include the cost of raising the public money.

Which estimator fits depends on how participants were chosen: a lottery
supports the simple comparison used here; a score cutoff supports
regression discontinuity; staggered cohort entry supports modern
difference-in-differences; and non-random selection requires matching or
synthetic-control approaches with stronger assumptions.

# 10. Reproducibility

``` r
sessionInfo()
```

    ## R version 4.5.2 (2025-10-31)
    ## Platform: aarch64-apple-darwin20
    ## Running under: macOS 27.2.1
    ## 
    ## Matrix products: default
    ## BLAS:   /System/Library/Frameworks/Accelerate.framework/Versions/A/Frameworks/vecLib.framework/Versions/A/libBLAS.dylib 
    ## LAPACK: /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1
    ## 
    ## locale:
    ## [1] C.UTF-8/C.UTF-8/C.UTF-8/C/C.UTF-8/C.UTF-8
    ## 
    ## time zone: America/New_York
    ## tzcode source: internal
    ## 
    ## attached base packages:
    ## [1] stats     graphics  grDevices utils     datasets  methods   base     
    ## 
    ## other attached packages:
    ## [1] patchwork_1.3.2 knitr_1.52      fixest_0.14.2   ggplot2_4.0.4  
    ## [5] purrr_1.2.2     tidyr_1.3.2     dplyr_1.2.1     haven_2.5.5    
    ## [9] here_1.0.2     
    ## 
    ## loaded via a namespace (and not attached):
    ##  [1] sandwich_3.1-1      generics_0.1.4      dreamerr_1.5.0     
    ##  [4] lattice_0.22-7      hms_1.1.4           digest_0.6.39      
    ##  [7] magrittr_2.0.4      evaluate_1.0.5      grid_4.5.2         
    ## [10] RColorBrewer_1.1-3  fastmap_1.2.0       rprojroot_2.1.1    
    ## [13] Formula_1.2-5       scales_1.4.0        stringmagic_1.2.0  
    ## [16] numDeriv_2016.8-1.1 textshaping_1.1.0   cli_3.6.6          
    ## [19] rlang_1.3.0         withr_3.0.2         yaml_2.3.12        
    ## [22] otel_0.2.0          tools_4.5.2         tzdb_0.5.0         
    ## [25] forcats_1.0.1       vctrs_0.7.3         R6_2.6.1           
    ## [28] zoo_1.8-14          lifecycle_1.0.5     ragg_1.5.1         
    ## [31] pkgconfig_2.0.3     pillar_1.11.1       gtable_0.3.6       
    ## [34] glue_1.8.0          Rcpp_1.1.0          systemfonts_1.3.6  
    ## [37] xfun_0.57           tibble_3.3.0        tidyselect_1.2.1   
    ## [40] farver_2.1.2        htmltools_0.5.9     nlme_3.1-168       
    ## [43] labeling_0.4.3      rmarkdown_2.32      svglite_2.3.0      
    ## [46] readr_2.2.0         compiler_4.5.2      S7_0.2.1
