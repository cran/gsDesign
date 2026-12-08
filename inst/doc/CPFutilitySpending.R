## ----cran-check, include = FALSE----------------------------------------------
# R CMD check re-builds vignettes only to check that they build; the
# installed vignettes come from R CMD build and keep their full output.
# Skip evaluation in that re-build unless NOT_CRAN is "true".
if (nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")) &&
  !identical(Sys.getenv("NOT_CRAN"), "true")) {
  knitr::knit_exit()
}

## ----setup, include=FALSE-----------------------------------------------------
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
options(width = 80)

## ----libraries, message=FALSE-------------------------------------------------
library(gsDesign)
library(lt)
library(ggplot2)

## ----verification-helper------------------------------------------------------
check_cp <- function(design, target, i = seq_along(target), tol = 1e-4) {
  achieved <- vapply(i, function(j) {
    theta <- design$lower$bound[j] / sqrt(design$n.I[j])
    sum(gsCP(design, i = j, zi = design$lower$bound[j], theta = theta)$upper$prob)
  }, numeric(1))
  stopifnot(max(abs(achieved - target)) <= tol)
  stopifnot(abs(sum(design$upper$prob[, 2]) - (1 - design$beta)) < 2e-5)
  out <- data.frame(
    Analysis = i, Target = target, CP = achieved,
    Residual = achieved - target
  )
  size_label <- if (inherits(design, "gsSurv")) "Events" else if (design$n.fix > 1) {
    "Participants"
  } else "Information"
  out[[size_label]] <- round(design$n.I[i], 1)
  out
}

## ----one-parameter------------------------------------------------------------
x1 <- gsDesign(
  k = 3, test.type = 4, timing = c(.5, .75),
  sfu = sfLDOF, sfl = sfHSD, sflpar = 1,
  testLower = c(TRUE, FALSE, FALSE)
)
fit1 <- gsCPFutilitySpending(x1, target_cp = .3, i = 1)
fit1$cpFutilitySpending$sflpar
check_cp(fit1, .3) |> lt()

## ----survival-design----------------------------------------------------------
surv_design <- gsSurv(
  k = 3, test.type = 4, timing = c(.5, .75),
  sfu = sfLDOF, sfl = sfHSD,
  sflpar = fit1$cpFutilitySpending$sflpar,
  testLower = c(TRUE, FALSE, FALSE), ratio = 1
)
check_cp(surv_design, .3) |> lt()
gsBoundSummary(surv_design, digits = 4, exclude = "B-value") |>
  lt() |> lt_format(columns = c("Efficacy", "Futility"), decimals = 4)

## ----predictive-power-calibration---------------------------------------------
pp_reference <- surv_design
fit_pp <- gsPPFutilitySpending(pp_reference, target_pp = .3, i = 1)
surv_pp <- fit_pp
# The normalized prior is retained for independent verification with gsPP().
prior <- fit_pp$ppFutilitySpending$prior
achieved_pp <- gsPP(
  surv_pp, i = 1, zi = surv_pp$lower$bound[1],
  theta = prior$z, wgts = prior$wgts
)
stopifnot(abs(achieved_pp - .3) <= 1e-4)
stopifnot(abs(sum(surv_pp$upper$prob[, 2]) - .9) < 2e-5)
gsBoundSummary(surv_pp, digits = 4, exclude = "B-value") |>
  lt() |> lt_format(columns = c("Efficacy", "Futility"), decimals = 4)

## ----compare-cp-pp-survival---------------------------------------------------
survival_comparison <- function(design, label) {
  data.frame(
    Target = label,
    FutilityHR = gsHR(design$lower$bound[1], 1, design),
    BetaSpending = design$lower$spend[1],
    IA1Events = design$n.I[1], FinalEvents = max(design$n.I),
    MaximumN = max(design$N)
  )
}
rbind(
  survival_comparison(surv_design, "CP = 0.3"),
  survival_comparison(surv_pp, "PP = 0.3")
) |> lt() |>
  lt_format(columns = c("FutilityHR", "BetaSpending"), decimals = 4) |>
  lt_format(columns = c("IA1Events", "FinalEvents", "MaximumN"), decimals = 1)

## ----calendar-reference-------------------------------------------------------
calendar_args <- list(
  calendarTime = c(18, 27, 36), spending = "information",
  test.type = 4, sfu = sfLDOF, sfl = sfHSD, sflpar = 1,
  testLower = c(TRUE, FALSE, FALSE),
  lambdaC = log(2) / 12, hr = .7, ratio = 1,
  R = 12, minfup = 12
)
calendar_reference <- do.call(gsSurvCalendar, calendar_args)

## ----calendar-calibration-----------------------------------------------------
calendar_fit <- gsCPFutilitySpending(calendar_reference, target_cp = .2, i = 1)
calendar_design <- calendar_fit
stopifnot(max(abs(calendar_design$timing - calendar_reference$timing)) < 1e-6)
check_cp(calendar_design, .2) |> lt()
data.frame(
  Analysis = seq_len(calendar_design$k),
  Month = calendar_design$T,
  InformationFraction = calendar_design$timing,
  Events = round(calendar_design$n.I, 1)
) |> lt()
gsBoundSummary(calendar_design, digits = 4, exclude = "B-value") |>
  lt() |> lt_format(columns = c("Efficacy", "Futility"), decimals = 4)

## ----two-parameter------------------------------------------------------------
n_binomial <- nBinomial(p1 = .15, p2 = .10, alpha = .025, beta = .1, ratio = 1)
n_binomial
x2 <- gsDesign(
  k = 3, test.type = 4, timing = c(.4, .75), sfu = sfLDOF,
  n.fix = n_binomial, delta0 = 0, delta1 = .05, endpoint = "Binomial",
  testLower = c(TRUE, TRUE, FALSE)
)
target2 <- c(.2, .3)
fit2 <- gsCPFutilitySpending(x2, target_cp = target2, i = 1:2, sfl = sfCauchy)
check_cp(fit2, target2) |> lt()

## ----reconstruct-two----------------------------------------------------------
final2 <- gsDesign(
  k = 3, test.type = 4, timing = c(.4, .75),
  n.fix = n_binomial, delta0 = 0, delta1 = .05, endpoint = "Binomial",
  sfu = sfLDOF, sfl = sfCauchy,
  sflpar = fit2$cpFutilitySpending$sflpar,
  testLower = c(TRUE, TRUE, FALSE)
)
check_cp(final2, target2) |> lt()
gsBoundSummary(final2, deltaname = "p[C] - p[E]", Nname = "Participants",
               digits = 4, exclude = "B-value") |>
  lt() |> lt_format(columns = c("Efficacy", "Futility"), decimals = 4)

## ----binomial-sample-size-----------------------------------------------------
binomial_efficacy_only <- gsDesign(
  k = 3, test.type = 1, timing = c(.4, .75), sfu = sfLDOF,
  n.fix = n_binomial, delta0 = 0, delta1 = .05, endpoint = "Binomial"
)
binomial_sizes <- c(n_binomial, max(binomial_efficacy_only$n.I), max(final2$n.I))
data.frame(
  Design = c("Fixed, no interims", "Efficacy only", "Efficacy and CP-based futility"),
  MaximumTotalN = binomial_sizes,
  InflationPercent = 100 * (binomial_sizes / n_binomial - 1)
) |> lt() |> lt_format(columns = c("MaximumTotalN", "InflationPercent"), decimals = 1)

## ----risk-difference-at-bound-------------------------------------------------
data.frame(
  Analysis = 1:2,
  Participants = round(final2$n.I[1:2], 1),
  FutilityRiskDifference = gsDelta(final2$lower$bound[1:2], 1:2, final2),
  EfficacyRiskDifference = gsDelta(final2$upper$bound[1:2], 1:2, final2)
) |> lt()

## ----compare-families---------------------------------------------------------
families <- c(
  "sfLogistic", "sfBetaDist", "sfCauchy", "sfNormal",
  "sfExtremeValue", "sfExtremeValue2"
)
fits2 <- setNames(lapply(families, function(family) {
  if (family == "sfCauchy") return(fit2)
  gsCPFutilitySpending(x2, target_cp = target2, i = 1:2, sfl = family)
}), families)
invisible(lapply(fits2, check_cp, target = target2))
spending_curves <- do.call(rbind, lapply(names(fits2), function(family) {
  fit <- fits2[[family]]
  times <- sort(unique(c(seq(0, 1, length.out = 501), .4, .75)))
  data.frame(
    Family = family, Time = times,
    Spending = fit$lower$sf(fit$beta, times, fit$lower$param)$spend
  )
}))

## ----spending-plot, fig.cap="Cumulative Type II error spending for six calibrated families. Dashed lines mark the interim information fractions; black points mark their common spending, up to calibration tolerance."----
spending_plot <- ggplot(spending_curves, aes(Time, Spending, colour = Family)) +
  geom_vline(xintercept = c(.4, .75), linetype = "dashed", colour = "grey65") +
  geom_line(linewidth = .8) +
  geom_point(
    data = subset(spending_curves, Family == "sfCauchy" & Time %in% c(.4, .75)),
    colour = "black", size = 2.2
  ) +
  scale_colour_manual(values = c(
    sfLogistic = "#0072B2", sfBetaDist = "#D55E00", sfCauchy = "#7B3294",
    sfNormal = "#009E73", sfExtremeValue = "#E69F00", sfExtremeValue2 = "#CC79A7"
  )) +
  scale_x_continuous(breaks = c(0, .25, .4, .75, 1)) +
  labs(x = "Information fraction", y = "Cumulative Type II error spending",
       colour = "Spending family") +
  theme_classic(base_size = 12) +
  theme(legend.position = "bottom") +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE))
spending_plot

## ----piecewise-linear---------------------------------------------------------
n_normal <- nNormal(delta1 = .5, sd = 1.1, alpha = .025, beta = .1, ratio = 1)
n_normal
x3 <- gsDesign(
  k = 4, test.type = 4, timing = c(.3, .5, .7), sfu = sfLDOF,
  n.fix = n_normal, delta0 = 0, delta1 = .5, endpoint = "Normal",
  testLower = c(TRUE, TRUE, TRUE, FALSE)
)
target3 <- c(.2, .3, .3)
fit3 <- gsCPFutilitySpending(
  x3, target_cp = target3, i = 1:3, sfl = sfLinear,
  control = list(start = c(.85, .95, .98))
)
check_cp(fit3, target3) |> lt()
fit3$cpFutilitySpending$sflpar

## ----linear-knots-------------------------------------------------------------
knots <- data.frame(
  Analysis = 1:3,
  Participants = round(fit3$n.I[1:3], 1),
  Time = x3$lower$sTime[1:3],
  CumulativeProportion = fit3$cpFutilitySpending$free_parameters
)
knots |> lt()
stopifnot(
  all(knots$CumulativeProportion > 0 & knots$CumulativeProportion < 1),
  all(diff(knots$CumulativeProportion) > 0)
)

## ----reconstruct-three--------------------------------------------------------
final3 <- gsDesign(
  k = 4, test.type = 4, timing = c(.3, .5, .7),
  n.fix = n_normal, delta0 = 0, delta1 = .5, endpoint = "Normal",
  sfu = sfLDOF, sfl = sfLinear,
  sflpar = fit3$cpFutilitySpending$sflpar,
  testLower = c(TRUE, TRUE, TRUE, FALSE)
)
check_cp(final3, target3) |> lt()
gsBoundSummary(final3, deltaname = "Mean difference", Nname = "Participants",
               digits = 4, exclude = "B-value") |>
  lt() |> lt_format(columns = c("Efficacy", "Futility"), decimals = 4)

## ----normal-sample-size-------------------------------------------------------
normal_efficacy_only <- gsDesign(
  k = 4, test.type = 1, timing = c(.3, .5, .7), sfu = sfLDOF,
  n.fix = n_normal, delta0 = 0, delta1 = .5, endpoint = "Normal"
)
normal_sizes <- c(n_normal, max(normal_efficacy_only$n.I), max(final3$n.I))
data.frame(
  Design = c("Fixed, no interims", "Efficacy only", "Efficacy and CP-based futility"),
  MaximumTotalN = normal_sizes,
  InflationPercent = 100 * (normal_sizes / n_normal - 1)
) |> lt() |> lt_format(columns = c("MaximumTotalN", "InflationPercent"), decimals = 1)

## ----different-targets--------------------------------------------------------
target_varying <- c(.1, .2, .3)
fit_varying <- gsCPFutilitySpending(
  x3, target_cp = target_varying, i = 1:3, sfl = "sfLinear",
  control = list(start = c(.65, .85, .93))
)
check_cp(fit_varying, target_varying) |> lt()
gsBoundSummary(fit_varying, deltaname = "Mean difference", Nname = "Participants",
               digits = 4, exclude = "B-value") |>
  lt() |> lt_format(columns = c("Efficacy", "Futility"), decimals = 4)

