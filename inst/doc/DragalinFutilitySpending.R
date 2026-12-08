## ----cran-check, include = FALSE------------------------
# R CMD check re-builds vignettes only to check that they build; the
# installed vignettes come from R CMD build and keep their full output.
# Skip evaluation in that re-build unless NOT_CRAN is "true".
if (nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")) &&
  !identical(Sys.getenv("NOT_CRAN"), "true")) {
  knitr::knit_exit()
}

## ----setup, include=FALSE---------------------------------------------------------------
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
options(width = 90)

## ----libraries, message=FALSE-----------------------------------------------------------
library(gsDesign)
library(ggplot2)

## ----dragalin-reference-----------------------------------------------------------------
effect_sd <- 70
effect_h1 <- 33
prior <- normalGrid(mu = effect_h1 / (2 * effect_sd),
                    sigma = 16 / (2 * effect_sd))
prior$wgts <- prior$wgts / sum(prior$wgts)

reference <- gsDesign(
  k = 2, test.type = 4, delta = effect_h1 / (2 * effect_sd),
  n.I = c(72, 144), maxn.IPlan = 144,
  testUpper = c(FALSE, TRUE), sfl = sfHSD, sflpar = 0, r = 32
)

## ----fixed-benchmark--------------------------------------------------------------------
fixed_benchmark <- structure(
  list(k = 1L, test.type = 4L, n.I = 230,
       upper = list(bound = qnorm(.975)),
       lower = list(bound = qnorm(.975)), r = 32L, overrun = 0),
  class = "gsDesign"
)
benchmark <- gsPOS(fixed_benchmark, theta = prior$z, wgts = prior$wgts)
benchmark

## ----dragalin-fit-----------------------------------------------------------------------
fit_dragalin <- gsCPOSFutilitySpending(
  reference, target_cpos = benchmark, i = 1, prior = prior,
  mode = "fixed_information"
)
dragalin_results <- c(
  Target_assurance = benchmark,
  Achieved_assurance = gsCPOS(1, fit_dragalin, prior$z, prior$wgts),
  Interim_N = fit_dragalin$n.I[1],
  Final_N = fit_dragalin$n.I[2],
  Effect_at_futility = fit_dragalin$lower$bound[1] *
    2 * effect_sd / sqrt(fit_dragalin$n.I[1]),
  Overall_power_H1 = sum(fit_dragalin$upper$prob[, 2]),
  Fitted_beta = fit_dragalin$beta,
  Fitted_sflpar = fit_dragalin$cposFutilitySpending$sflpar
)
data.frame(Quantity = names(dragalin_results), Value = unname(dragalin_results)) |>
  knitr::kable(digits = 4)

## ----comparison-reference---------------------------------------------------------------
n_fixed <- nNormal(delta1 = effect_h1, sd = effect_sd, beta = .15)
x <- gsDesign(
  k = 3, test.type = 4, n.fix = n_fixed, beta = .15,
  timing = c(.4, .75), delta1 = effect_h1,
  sfu = sfLDOF, sfl = sfHSD, sflpar = -2,
  testLower = c(TRUE, FALSE, FALSE)
)
data.frame(Fixed_design_N = n_fixed, Sequential_reference_N = tail(x$n.I, 1)) |>
  knitr::kable(digits = 2)

## ----assurance-comparison---------------------------------------------------------------
fit_cpos <- gsCPOSFutilitySpending(x, target_cpos = .80, i = 1, prior = prior)
fit_ca <- gsCPOSFutilitySpending(x, target_cpos = .80, i = 1, prior = prior,
                               mode = "fixed_information")

stopifnot(identical(fit_ca$n.I, x$n.I),
          identical(fit_ca$upper$bound, x$upper$bound))

## ----pos-comparison---------------------------------------------------------------------
fit_pos <- gsPOSFutilitySpending(
  x, target_pos = .7206, prior = prior,
  control = list(start = 0, lower = -2, upper = 2, pos_tol = 1e-7)
)

## ----independent-verification-----------------------------------------------------------
verification <- data.frame(
  Method = c("Power-preserving CA", "Fixed information CA", "Unconditional POS"),
  Target = c(.80, .80, .7206),
  Achieved = c(gsCPOS(1, fit_cpos, prior$z, prior$wgts),
               gsCPOS(1, fit_ca, prior$z, prior$wgts),
               gsPOS(fit_pos, prior$z, prior$wgts))
)
knitr::kable(verification, digits = 6)
stopifnot(max(abs(verification$Achieved - verification$Target)) < 1e-4)

# Verify that total beta and the fitted lower spending agree.
desired_beta <- fit_ca$lower$sf(
  fit_ca$beta, fit_ca$lower$sTime, fit_ca$lower$param
)$spend
# At the inactive second futility look, spending is deferred.
desired_beta[2] <- desired_beta[1]
stopifnot(max(abs(cumsum(fit_ca$lower$prob[, 2]) - desired_beta)) < 1e-5)

## ----replay-----------------------------------------------------------------------------
replay <- gsDesign(
  k = 3, test.type = 4, n.fix = n_fixed, beta = .15,
  timing = c(.4, .75), delta1 = effect_h1,
  sfu = sfLDOF, sfl = sfHSD,
  sflpar = fit_cpos$cposFutilitySpending$sflpar,
  testLower = c(TRUE, FALSE, FALSE)
)
gsCPOS(1, replay, prior$z, prior$wgts)

## ----operating-characteristics----------------------------------------------------------
designs <- list(Reference = x, "Power-preserving CA" = fit_cpos,
                "Fixed information CA" = fit_ca, "Unconditional POS" = fit_pos)
operating <- do.call(rbind, lapply(names(designs), function(label) {
  d <- designs[[label]]
  p <- gsProbability(d = d, theta = c(0, x$delta))
  data.frame(
    Method = label, Max_N = tail(d$n.I, 1),
    Inflation_percent = 100 * (tail(d$n.I, 1) / n_fixed - 1),
    Actual_type_I = sum(p$upper$prob[, 1]),
    Power_H1 = sum(p$upper$prob[, 2]),
    POS = gsPOS(d, prior$z, prior$wgts),
    CA_at_IA1 = gsCPOS(1, d, prior$z, prior$wgts),
    Futility_H0 = sum(p$lower$prob[-d$k, 1]),
    Futility_H1 = sum(p$lower$prob[-d$k, 2]),
    EN_H0 = p$en[1], EN_H1 = p$en[2]
  )
}))
knitr::kable(operating[c("Method", "Max_N", "Inflation_percent",
                        "Actual_type_I", "Power_H1")], digits = 4)
knitr::kable(operating[c("Method", "POS", "CA_at_IA1",
                        "Futility_H0", "Futility_H1")], digits = 4)
knitr::kable(operating[c("Method", "EN_H0", "EN_H1")], digits = 2)

## ----power-curves-----------------------------------------------------------------------
effect <- seq(-10, 66, length.out = 101)
curves <- do.call(rbind, lapply(names(designs), function(label) {
  p <- gsProbability(d = designs[[label]], theta = effect / (2 * effect_sd))
  data.frame(Effect = effect, Power = colSums(p$upper$prob), Method = label)
}))
ggplot(curves, aes(Effect, Power, colour = Method, linetype = Method)) +
  geom_line(linewidth = .8) +
  geom_vline(xintercept = effect_h1, colour = "grey60", linetype = 3) +
  labs(x = "True difference in means", y = "Probability of efficacy rejection") +
  theme_minimal() + theme(legend.position = "bottom") +
  guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2))

## ----bound-effects----------------------------------------------------------------------
bounds <- do.call(rbind, lapply(names(designs), function(label) {
  d <- designs[[label]]
  lower_effect <- d$lower$bound * 2 * effect_sd / sqrt(d$n.I)
  lower_effect[!d$testLower] <- NA_real_
  data.frame(Method = label, Analysis = seq_len(d$k), N = d$n.I,
             Efficacy_effect = d$upper$bound * 2 * effect_sd / sqrt(d$n.I),
             Futility_effect = lower_effect)
}))
knitr::kable(bounds, digits = 3)

## ----bound-summary----------------------------------------------------------------------
gsBoundSummary(fit_ca, prior = prior, exclude = "B-value", digits = 4)

## ----spending-curves--------------------------------------------------------------------
times <- seq(0, 1, length.out = 301)
spending <- do.call(rbind, lapply(names(designs), function(label) {
  d <- designs[[label]]
  data.frame(Time = times, Spend = d$lower$sf(d$beta, times, d$lower$param)$spend,
             Method = label)
}))
ggplot(spending, aes(Time, Spend, colour = Method, linetype = Method)) +
  geom_line(linewidth = .8) +
  geom_vline(xintercept = c(.4, .75), colour = "grey70", linetype = 3) +
  labs(x = "Information fraction", y = "Cumulative beta spending") +
  theme_minimal() + theme(legend.position = "bottom") +
  guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2))

