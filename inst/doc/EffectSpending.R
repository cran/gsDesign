## ----cran-check, include = FALSE--------------------------------------------------------
# R CMD check re-builds vignettes only to check that they build; the
# installed vignettes come from R CMD build and keep their full output.
# Skip evaluation in that re-build unless NOT_CRAN is "true".
if (nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")) &&
  !identical(Sys.getenv("NOT_CRAN"), "true")) {
  knitr::knit_exit()
}

## ----setup, include=FALSE----------------------------------------------------------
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
options(width = 85)

## ----libraries, message=FALSE------------------------------------------------------
library(gsDesign)
library(ggplot2)

## ----reference---------------------------------------------------------------------
n_fixed <- nNormal(delta1 = .2, sd = 1)
x <- gsDesign(
  k = 3, test.type = 8, n.fix = n_fixed, delta1 = .2,
  timing = c(.4, .75), sfu = sfHSD, sfupar = 0,
  sfl = sfHSD, sflpar = 0, sfharm = sfHSD, sfharmparam = 0,
  astar = .05
)
n_fixed

## ----joint-fit---------------------------------------------------------------------
fit <- gsEffectSpending(
  x,
  target_effect = c(.185346, .064696, -.161755),
  i = c(1, 1, 1),
  bound = c("efficacy", "futility", "harm"),
  spending = list(efficacy = sfHSD, futility = sfHSD, harm = sfHSD),
  effect = list(endpoint = "mean_difference"),
  control = list(effect_tol = 1e-5)
)
knitr::kable(fit$effectSpending$targets, digits = 6)
fit$effectSpending$free_parameters

## ----replay------------------------------------------------------------------------
replay <- do.call(gsDesign, fit$effectSpending$replay)
achieved <- gsDelta(
  c(replay$upper$bound[1], replay$lower$bound[1], replay$harm$bound[1]),
  i = c(1, 1, 1), x = replay
)
stopifnot(max(abs(achieved - fit$effectSpending$targets$target_effect)) < 1e-5)

p <- gsProbability(d = replay, theta = c(0, replay$delta))
knitr::kable(data.frame(
  Quantity = c("Fixed design N", "Reference maximum N", "Fitted maximum N",
               "Inflation over fixed design (%)", "Actual type I error",
               "Power at planned alternative"),
  Value = c(n_fixed, tail(x$n.I, 1), tail(replay$n.I, 1),
            100 * (tail(replay$n.I, 1) / n_fixed - 1),
            sum(p$upper$prob[, 1]), sum(p$upper$prob[, 2]))
), digits = 4)

## ----all-bounds--------------------------------------------------------------------
bounds <- data.frame(
  Analysis = seq_len(replay$k), N = replay$n.I,
  Efficacy_effect = gsDelta(replay$upper$bound, seq_len(replay$k), replay),
  Futility_effect = gsDelta(replay$lower$bound, seq_len(replay$k), replay),
  Harm_effect = gsDelta(replay$harm$bound, seq_len(replay$k), replay)
)
knitr::kable(bounds, digits = 4)
gsBoundSummary(replay, exclude = "B-value", digits = 4)

## ----spending-curves---------------------------------------------------------------
times <- seq(0, 1, length.out = 201)
slots <- c(efficacy = "upper", futility = "lower", harm = "harm")
budget <- c(efficacy = replay$alpha, futility = replay$beta, harm = replay$astar)
curves <- do.call(rbind, lapply(names(slots), function(b) {
  s <- replay[[slots[[b]]]]
  data.frame(Time = times,
             Fraction = s$sf(budget[b], times, s$param)$spend / budget[b],
             Boundary = b)
}))
ggplot(curves, aes(Time, Fraction, colour = Boundary, linetype = Boundary)) +
  geom_line(linewidth = .9) +
  geom_vline(xintercept = c(.4, .75), linetype = 3, colour = "grey65") +
  labs(x = "Information fraction", y = "Fraction of corresponding spending budget") +
  theme_minimal() + theme(legend.position = "bottom")

## ----risk-difference---------------------------------------------------------------
n_binomial <- nBinomial(p1 = .1, p2 = .2)
rd <- gsDesign(
  k = 3, test.type = 4, timing = c(.4, .75),
  n.fix = n_binomial, delta0 = 0, delta1 = .1,
  sfl = sfLogistic, sflpar = c(0, 1)
)
# Use attainable reference effects to demonstrate parameter recovery.
rd_targets <- gsDelta(rd$lower$bound[1:2], 1:2, rd)
rd_fit <- gsEffectSpending(
  rd, rd_targets, i = 1:2, spending = sfLogistic,
  effect = list(endpoint = "risk_difference"),
  control = list(start = c(-.1, 1.1))
)
knitr::kable(rd_fit$effectSpending$targets, digits = 5)
knitr::kable(data.frame(
  Fixed_N = n_binomial, Maximum_N = tail(rd_fit$n.I, 1),
  Inflation_percent = 100 * (tail(rd_fit$n.I, 1) / n_binomial - 1)
), digits = 2)

## ----hazard-ratio------------------------------------------------------------------
hr_effect <- list(information = "events", ratio = 2, hr0 = 1.1, hr1 = .7)
delta_events <- abs(log(.7 / 1.1)) * sqrt(2) / 3
hr_reference <- gsDesign(k = 3, test.type = 4, delta = delta_events, sflpar = 1)
hr_for_summary <- hr_reference
hr_for_summary$hr <- .7
hr_for_summary$hr0 <- 1.1
hr_target <- gsHR(hr_reference$lower$bound[1], 1, hr_for_summary, ratio = 2)

hr_fit <- gsEffectSpending(
  hr_reference, hr_target, scale = "hr", effect = hr_effect,
  control = list(start = 0)
)
knitr::kable(hr_fit$effectSpending$targets, digits = 5)
data.frame(
  Analysis = seq_len(hr_fit$k), Events = hr_fit$n.I,
  Futility_HR = gsHR(hr_fit$lower$bound, seq_len(hr_fit$k), hr_fit, ratio = 2)
) |> knitr::kable(digits = 4)

## ----diagnostics-------------------------------------------------------------------
fit$effectSpending[c("local_rank", "locally_identified", "condition_number",
                     "harm_futility_coincidence")]

