## ----cran-check, include = FALSE------------------------
# R CMD check re-builds vignettes only to check that they build; the
# installed vignettes come from R CMD build and keep their full output.
# Skip evaluation in that re-build unless NOT_CRAN is "true".
if (nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")) &&
  !identical(Sys.getenv("NOT_CRAN"), "true")) {
  knitr::knit_exit()
}

## ----include=FALSE------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  dev = "png",
  dev.args = list(type = "cairo", antialias = "gray"),
  dpi = 80,
  fig.retina = 2,
  fig.width = 7.2916667,
  fig.asp = 0.618,
  fig.align = "center",
  out.width = "80%"
)

options(width = 68)

## ----echo=FALSE, message=FALSE, warning=FALSE---------------------
library(gsDesign)
library(knitr)
library(lt)

## ----sparse-design------------------------------------------------
sparse <- gsSurvPower(
  k = 3, test.type = 6,
  alpha = .025, sided = 1,
  astar = .1, sfl = sfLDPocock,
  targetEvents = c(6, 23, 40),
  lambdaC = .001, hr = .8, hr0 = 1,
  gamma = 100, R = 16, ratio = 1, eta = 0
)
# Use the planned final event count as the explicit spending denominator.
event_fraction <- sparse$n.I / tail(sparse$n.I, 1)
sparse_exact <- toBinomialExact(
  sparse, usTime = event_fraction, lsTime = event_fraction
)

## ----sparse-boundaries--------------------------------------------
approx_hr <- function(x, n) ifelse(x >= 0 & x <= n, x / (n - x), NA_real_)
data.frame(
  `Total deaths` = sparse_exact$n.I,
  `Experimental deaths for harm (at least)` = sparse_exact$upper$bound,
  `Approximate HR at harm cutoff` =
    approx_hr(sparse_exact$upper$bound, sparse_exact$n.I),
  `Cumulative harm probability under HR=1` =
    cumsum(sparse_exact$upper$prob[, 1]),
  `Experimental deaths for efficacy (at most)` = sparse_exact$lower$bound,
  `Approximate HR at efficacy cutoff` =
    approx_hr(sparse_exact$lower$bound, sparse_exact$n.I),
  check.names = FALSE
) |> lt() |> lt_format(columns = c(3, 4, 6), decimals = 3) |>
  lt_header("Exact boundaries, approximate hazard ratios and null harm crossing probabilities")

# Efficacy Type I error is evaluated ignoring the non-binding harm boundary.
efficacy_without_harm <- gsBinomialExact(
  k = sparse_exact$k, theta = .5, n.I = sparse_exact$n.I,
  a = sparse_exact$lower$bound, b = sparse_exact$n.I + 1L
)
stopifnot(sum(efficacy_without_harm$lower$prob) <= sparse$alpha + 1e-10)

## ----sparse-type8-------------------------------------------------
sparse8 <- gsSurvPower(
  k = 3, test.type = 8,
  alpha = .025, sided = 1,
  astar = .1, sfharm = sfLDPocock,
  sfl = sfHSD, sflpar = -2, testLower = c(TRUE, TRUE, FALSE),
  targetEvents = c(6, 23, 40),
  lambdaC = .001, hr = .8, hr0 = 1,
  gamma = 100, R = 16, ratio = 1, eta = 0
)
sparse8_exact <- toBinomialExact(
  sparse8, usTime = event_fraction, lsTime = event_fraction
)
data.frame(
  `Total deaths` = sparse8_exact$n.I,
  `Experimental deaths for harm (at least)` = sparse8_exact$harm$bound,
  `Experimental deaths for futility (at least)` = sparse8_exact$futility$bound,
  `Experimental deaths for efficacy (at most)` = sparse8_exact$lower$bound,
  check.names = FALSE
) |> lt() |>
  lt_header("Type 8 exact boundaries (futility is inactive at the final analysis)")

## ----sparse-type8-compare-----------------------------------------
compare <- data.frame(
  `True HR` = c(1, .8),
  `Type 6 harm` = colSums(sparse_exact$upper$prob),
  `Type 8 harm` = colSums(sparse8_exact$harm$prob),
  `Type 8 futility` = colSums(sparse8_exact$futility$prob),
  check.names = FALSE
)
stopifnot(identical(sparse_exact$upper$bound, sparse8_exact$harm$bound))
compare |> lt() |> lt_format(columns = 2:4, decimals = 3) |>
  lt_header("Harm and futility stopping probabilities with and without futility")

## ----sparse-sensitivity-------------------------------------------
harm_hr <- c(1, 1.25, 1.5, 2)
harm_oc <- gsBinomialExact(
  k = sparse_exact$k, theta = harm_hr / (1 + harm_hr),
  n.I = sparse_exact$n.I,
  a = sparse_exact$lower$bound, b = sparse_exact$upper$bound
)
data.frame(
  `True mortality HR` = harm_hr,
  `Probability of a harm signal` = colSums(harm_oc$upper$prob),
  check.names = FALSE
) |> lt() |> lt_format(columns = 2, decimals = 3) |>
  lt_header("Probability of a harm signal by mortality hazard ratio")

## ----sparse-precision---------------------------------------------
p_upper <- binom.test(20, 40, alternative = "less", conf.level = .95)$conf.int[2]
hr_upper <- p_upper / (1 - p_upper)
data.frame(
  `Experimental deaths` = 20, `Control deaths` = 20,
  `One-sided 95% upper HR bound` = hr_upper,
  check.names = FALSE
) |> lt() |> lt_format(columns = 3, decimals = 2) |>
  lt_header("Mortality precision at a single fixed analysis")

## ----sparse-ci----------------------------------------------------
reviews_deaths <- c(5, 19, 37)
reviews_exp <- c(3, 9, 17)
calendar_clock <- sparse$T / tail(sparse$T, 1)
ci_os <- repeatedCIBinomialExact(
  sparse, n.I = reviews_deaths, x = reviews_exp,
  conf.level = .8, sfu = sfLDPocock,
  usTime = reviews_deaths / 40
)
ci_calendar <- repeatedCIBinomialExact(
  sparse, n.I = reviews_deaths, x = reviews_exp,
  conf.level = .8, sfu = sfLDPocock,
  usTime = calendar_clock, finalReview = 3
)
ci_hr <- function(ci, clock) data.frame(
  Clock = clock, Review = ci$Analysis, Deaths = ci$n.I,
  `Experimental deaths` = ci$x,
  `Estimated HR` = 1 - ci$estimate,
  `Lower HR limit` = 1 - ci$conf.high,
  `Upper HR limit` = 1 - ci$conf.low,
  check.names = FALSE
)
rbind(ci_hr(ci_os, "OS events"), ci_hr(ci_calendar, "Calendar")) |>
  lt() |> lt_format(columns = 5:7, decimals = 2) |>
  lt_header("Repeated 80% intervals (Pocock, 0.10 per tail) with two clocks")

## ----sparse-ci-zero-----------------------------------------------
zero <- repeatedCIBinomialExact(
  sparse, n.I = c(0, 5, 19, 19), x = c(0, 3, 9, 9),
  conf.level = .8, sfu = sfLDPocock,
  usTime = c(.15, calendar_clock[1:2], 1), finalReview = 4
)
data.frame(
  Review = zero$Analysis, Deaths = zero$n.I,
  `Lower HR limit` = 1 - zero$conf.high,
  `Upper HR limit` = 1 - zero$conf.low,
  check.names = FALSE
) |> lt() |> lt_format(columns = 3:4, decimals = 2) |>
  lt_header("Repeated intervals with zero and unchanged death counts")

## ----sparse-ci-gap------------------------------------------------
gap <- repeatedCIBinomialExact(
  sparse, n.I = c(6, 23, 40), x = c(3, 10, 18),
  conf.level = .9, sfu = sfLDPocock, usTime = event_fraction
)
round(c(
  `Lower HR limit` = 1 - gap$conf.high[3],
  `Upper HR limit` = 1 - gap$conf.low[3]
), 3)

## ----sparse-mue---------------------------------------------------
mue_deaths <- c(6, 23, 40)
mue_exp <- c(5, 16, 25)
mue <- sequentialMedianEstimate(
  sparse, n.I = mue_deaths,
  Z = (mue_deaths / 2 - mue_exp) / sqrt(mue_deaths / 4),
  bound = "harm"
)
data.frame(
  Review = mue$Analysis, Deaths = mue$n.I, `Experimental deaths` = mue_exp,
  `Conventional HR` = mue$estimate,
  `Sequential lower` = mue$lower, `Sequential upper` = mue$upper,
  `Median unbiased HR` = mue$median_unbiased,
  check.names = FALSE
) |> lt() |> lt_format(columns = 4:7, decimals = 2) |>
  lt_header("Median unbiased hazard ratio estimates using harm spending")

## ----sparse-mue-exact---------------------------------------------
mue_exact <- sequentialMedianEstimateBinomialExact(
  sparse, n.I = mue_deaths, x = mue_exp, sfu = sfLDPocock, scale = "HR"
)
data.frame(
  Review = mue$Analysis, Deaths = mue$n.I,
  `Normal: conventional` = mue$estimate,
  `Normal: median unbiased` = mue$median_unbiased,
  `Exact: conventional` = mue_exact$estimate,
  `Exact: median unbiased` = mue_exact$median_unbiased,
  check.names = FALSE
) |> lt() |> lt_format(columns = 3:6, decimals = 2) |>
  lt_header("Normal and exact binomial hazard ratio estimates using harm spending")

## -----------------------------------------------------------------
x8 <- gsSurvCalendar(
  test.type = 8,
  alpha = 0.0125,
  beta = 0.1,
  astar = 0.1,
  calendarTime = c(12, 24, 36, 48, 60),
  sfu = sfLDOF,
  sfl = sfHSD, sflpar = -2,
  sfharm = sfLDPocock,
  lambdaC = log(2) / 36,
  hr = 0.75,
  R = 18,
  minfup = 42
)

## -----------------------------------------------------------------
cat(strwrap(summary(x8), width = 65), sep = "\n")

## -----------------------------------------------------------------
gsBoundSummary(x8) |>
  lt() |>
  lt_header("Non-binding design: boundary summary")

## -----------------------------------------------------------------
bounds <- data.frame(
  Analysis = 1:x8$k,
  Month = x8$T,
  Events = ceiling(x8$n.I),
  Harm = round(x8$harm$bound, 2),
  Futility = round(x8$lower$bound, 2),
  Efficacy = round(x8$upper$bound, 2)
)
bounds |>
  lt() |>
  lt_header("Z-value boundaries at each analysis")

## -----------------------------------------------------------------
harm_no_futility <- gsProbability(
  k = x8$k, theta = x8$theta, n.I = x8$n.I,
  a = x8$harm$bound, b = x8$upper$bound
)$lower$prob
probs <- data.frame(
  Scenario = c(rep("Under H0 (HR=1)", x8$k), rep("Under H1 (HR=0.75)", x8$k)),
  Analysis = rep(1:x8$k, 2),
  Month = rep(x8$T, 2),
  `P(Efficacy)` = c(cumsum(x8$upper$prob[, 1]), cumsum(x8$upper$prob[, 2])),
  `P(Futility only)` = c(cumsum(x8$lower$prob[, 1]), cumsum(x8$lower$prob[, 2])),
  `P(Harm)` = c(cumsum(x8$harm$prob[, 1]), cumsum(x8$harm$prob[, 2])),
  `P(Harm, no futility)` = c(
    cumsum(harm_no_futility[, 1]), cumsum(harm_no_futility[, 2])
  ),
  `Harm spending (H0)` = c(cumsum(x8$harm$spend), rep(NA_real_, x8$k)),
  `P(Futility or Harm)` = c(
    cumsum(x8$lower$prob[, 1] + x8$harm$prob[, 1]),
    cumsum(x8$lower$prob[, 2] + x8$harm$prob[, 2])
  ),
  check.names = FALSE
)
probs |>
  lt() |>
  lt_format(columns = 4:9, decimals = 4) |>
  lt_header("Cumulative boundary crossing probabilities") |>
  lt_footnote(
    paste(
      "No-futility harm probabilities retain earlier harm and efficacy stops.",
      "Compare with the cumulative harm spending target under H0 only.",
      "Do not add this column to actual stopping probabilities."
    ),
    where = "column", columns = "P(Harm, no futility)"
  )

## -----------------------------------------------------------------
xh <- gsDesign(
  test.type = 8, timing = c(.5, .75),
  testUpper = c(FALSE, TRUE, TRUE),
  testLower = c(TRUE, FALSE, FALSE),
  testHarm = TRUE
)
harm_without_futility <- gsProbability(
  k = xh$k, theta = 0, n.I = xh$n.I,
  a = xh$harm$bound, b = xh$upper$bound
)
data.frame(
  Analysis = c("IA1", "IA2", "Final"),
  `Harm Z` = xh$harm$bound,
  `Nominal harm p` = pnorm(xh$harm$bound),
  `Cumulative target` = cumsum(xh$harm$spend),
  `Harm without futility` = cumsum(harm_without_futility$lower$prob[, 1]),
  `Harm with futility` = cumsum(xh$harm$prob[, 1]),
  check.names = FALSE
) |> lt() |> lt_format(columns = 2:6, decimals = 4) |>
  lt_header("Harm calibration versus actual stopping under H0") |>
  lt::lt_footnote(
    paste(
      "Harm without futility retains earlier harm and efficacy stops.",
      "Harm with futility follows all active stopping rules;",
      "the latter is the cumulative harm$prob stored in the design."
    ),
    where = "column", columns = "Harm without futility"
  )

## -----------------------------------------------------------------
gsBoundSummary(
  xh, exclude = c("B-value", "Spending", "CP", "CP H1", "PP")
) |> lt() |>
  lt_header("Boundary summary with optional no-futility harm probabilities")

## ----fig.cap = "Z-value boundaries for non-binding harm bound design"----
plot(x8)

## ----fig.cap = "Boundary crossing probabilities for non-binding harm bound design"----
plot(x8, plottype = 2)

## ----fig.cap = "Approximate treatment effect at boundaries"-------
plot(x8, plottype = 3)

## ----fig.cap = "Spending functions for non-binding harm bound design"----
plot(x8, plottype = 5)

## ----fig.cap = "B-values at boundaries"---------------------------
plot(x8, plottype = 7)

## -----------------------------------------------------------------
x7 <- gsSurvCalendar(
  test.type = 7,
  alpha = 0.0125,
  beta = 0.1,
  astar = 0.1,
  calendarTime = c(12, 24, 36, 48, 60),
  sfu = sfLDOF,
  sfl = sfHSD, sflpar = -2,
  sfharm = sfLDPocock,
  lambdaC = log(2) / 36,
  hr = 0.75,
  R = 18,
  minfup = 42
)

## -----------------------------------------------------------------
comparison <- data.frame(
  Bound = c("Efficacy", "Futility", "Harm"),
  `Binding (type 7)` = c(
    paste(round(x7$upper$bound, 3), collapse = ", "),
    paste(round(x7$lower$bound, 3), collapse = ", "),
    paste(round(x7$harm$bound, 3), collapse = ", ")
  ),
  `Non-binding (type 8)` = c(
    paste(round(x8$upper$bound, 3), collapse = ", "),
    paste(round(x8$lower$bound, 3), collapse = ", "),
    paste(round(x8$harm$bound, 3), collapse = ", ")
  ),
  check.names = FALSE
)
comparison |>
  lt() |>
  lt_header("Comparison of binding vs. non-binding Z-value boundaries")

## -----------------------------------------------------------------
gsBoundSummary(x7) |>
  lt() |>
  lt_header("Binding design: boundary summary")

## -----------------------------------------------------------------
gsBoundSummary(x8, alpha = 0.025) |>
  lt() |>
  lt_header("Non-binding design: efficacy bounds at alternate alpha levels")

## -----------------------------------------------------------------
harm_nominal <- function(k, astar) {
  d <- gsDesign(k = k, test.type = 8, astar = astar)
  data.frame(
    Analyses = k, Total = astar, Look = seq_len(k),
    `Nominal harm p` = pnorm(d$harm$bound), check.names = FALSE
  )
}
rbind(harm_nominal(3, .1), harm_nominal(6, .1), harm_nominal(6, .2)) |>
  lt() |> lt_format(columns = 4, decimals = 4) |>
  lt_header("Nominal harm thresholds by number of analyses and total spending")

