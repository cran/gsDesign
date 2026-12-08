## ----cran-check, include = FALSE------------------------
# R CMD check re-builds vignettes only to check that they build; the
# installed vignettes come from R CMD build and keep their full output.
# Skip evaluation in that re-build unless NOT_CRAN is "true".
if (nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")) &&
  !identical(Sys.getenv("NOT_CRAN"), "true")) {
  knitr::knit_exit()
}

## ----include=FALSE--------------------------------------
knitr::opts_chunk$set(
  collapse = FALSE,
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

options(width = 58)

## ----message=FALSE, warning=FALSE-----------------------
library(gsDesign)
library(lt)

## -------------------------------------------------------
pi1 <- .7
ratio <- 3
p1 <- ratio / (ratio + 1 / (1 - pi1))
p1

## -------------------------------------------------------
1 - 1 / (ratio * (1 / p1 - 1))

## -------------------------------------------------------
pi0 <- .3
p0 <- ratio / (ratio + 1 / (1 - pi0))
p0

## -------------------------------------------------------
ve <- c(.5, .6, .65, .7, .75, .8)
prob_experimental <- ratio / (ratio + 1 / (1 - ve))
tibble::tibble(VE = ve, "P(Experimental)" = prob_experimental) |>
  lt() |>
  lt_format(columns = 2, decimals = 3)

## -------------------------------------------------------
alpha <- 0.025 # Type I error
beta <- 0.1 # Type II error (1 - power)
k <- 3 # number of analyses in group sequential design
timing <- c(.45, .7) # Relative timing of interim analyses compared to final
sfu <- sfHSD # Efficacy bound spending function (Hwang-Shih-DeCani)
sfupar <- -3 # Parameter for efficacy spending function
sfl <- sfHSD # Futility bound spending function (Hwang-Shih-DeCani)
sflpar <- -3 # Futility bound spending function parameter
timename <- "Month" # Time unit
failRate <- .002 # Exponential failure rate
dropoutRate <- .0001 # Exponential dropout rate
enrollDuration <- 8 # Enrollment duration
trialDuration <- 24 # Planned trial duration
VE1 <- .7 # Alternate hypothesis vaccine efficacy
VE0 <- .3 # Null hypothesis vaccine efficacy
ratio <- 3 # Experimental/Control enrollment ratio
test.type <- 4 # 1 for one-sided, 4 for non-binding futility

## -------------------------------------------------------
# Derive Group Sequential Design
# This determines final sample size
x <- gsSurv(
  k = k, test.type = test.type, alpha = alpha, beta = beta, timing = timing,
  sfu = sfu, sfupar = sfupar, sfl = sfl, sflpar = sflpar,
  lambdaC = failRate, eta = dropoutRate,
  # Translate vaccine efficacy to HR
  hr = 1 - VE1, hr0 = 1 - VE0,
  R = enrollDuration, T = trialDuration,
  minfup = trialDuration - enrollDuration, ratio = ratio
)

## -------------------------------------------------------
xx <- toInteger(x)
gsBoundSummary(xx,
  tdigits = 1, logdelta = TRUE, deltaname = "HR", Nname = "Events",
  exclude = c("B-value", "CP", "CP H1", "PP")
) |>
  lt() |>
  lt_header(
    title = "Initial group sequential approximation",
    subtitle = "Integer event counts at analyses"
  )

## ----results='asis'-------------------------------------
cat(summary(xx, timeunit = "months"))

## -------------------------------------------------------
xb <- toBinomialExact(x)

## -------------------------------------------------------
gsDesign::VEtable(xb, ve, tteDesign = x) |>
  lt()

## -------------------------------------------------------
efficacyNominalPValue <- pnorm(-xx$upper$bound)
efficacyNominalPValue

## -------------------------------------------------------
qbinom(p = efficacyNominalPValue, size = xx$n.I, prob = p0) - 1

## -------------------------------------------------------
xb$lower$bound

## -------------------------------------------------------
xb$init_approx$a
xb$init_approx$b

## -------------------------------------------------------
xb$upper$bound

## -------------------------------------------------------
# Exact design cumulative alpha-spending at efficacy bounds
# (non-binding)
nb <- gsBinomialExact(k = xb$k, theta = xb$theta, n.I = xb$n.I, b= xb$n.I + 1, a = xb$lower$bound)
cumsum(nb$lower$prob[,1])
# Targeted alpha-spending
xx$upper$sf(alpha, t = xx$timing, xx$upper$param)$spend

## -------------------------------------------------------
# Check that increasing any bound goes above cumulative spend
excess_alpha_spend <- matrix(0, nrow = nb$k, ncol=nb$k)
for(i in 1:xb$k){
  a <- xb$lower$bound
  a[i] <- a[i] + 1
  excess_alpha_spend[i,] <-
    cumsum(gsBinomialExact(k = xb$k, theta = xb$theta, n.I = xb$n.I, b= xb$n.I + 1, a = a)$lower$prob[,1])
}
excess_alpha_spend

## -------------------------------------------------------
# Cumulative beta-spending for exact design
cumsum(xb$upper$prob[,2])

## -------------------------------------------------------
# Targeted beta-spending
xx$lower$sf(beta, t = xx$timing, xx$lower$param)$spend

## -------------------------------------------------------
# Check that increasing any bound goes above cumulative spend
excess_beta_spend <- matrix(0, nrow = nb$k - 1, ncol=nb$k)
for(i in 1:(xb$k - 1)){
  b <- xb$upper$bound
  b[i] <- b[i] - 1
  excess_beta_spend[i,] <-
    cumsum(as.numeric(gsBinomialExact(k = xb$k, theta = xb$theta, n.I = xb$n.I, b = b, a = xb$lower$bound)$upper$prob[,2]))
}
excess_beta_spend

## -------------------------------------------------------
ebUpdate <- toBinomialExact(xx, observedEvents = c(20, 78))

## -------------------------------------------------------
ve_update <- c(.65, .75, .85)
VEtable(ebUpdate, ve_update) |>
  lt(title = "Updated Bounds for Actual Analyses from SPUTNIK trial")

## -------------------------------------------------------
exact_cp <- gsCPBinomialExact(
  ebUpdate,
  i = 1,
  x.i = 9,
  ve = c(.3, .5, .7)
)

tibble::tibble(
  VE = exact_cp$efficacy,
  `Conditional power` = exact_cp$conditional_power,
  `Conditional futility` = exact_cp$conditional_futility
) |>
  lt() |>
  lt_format(columns = 1:3, decimals = 3) |>
  lt_header("Exact Conditional Power after 9 of 20 Experimental Group Events")

## -------------------------------------------------------
future_ve <- seq(0, .9, by = .02)
interim_outcomes <- c(
  "Below efficacy bound: 5 of 20" = 5,
  "Above efficacy bound: 7 of 20" = 7,
  "Below futility bound: 15 of 20" = 15,
  "Above futility bound: 17 of 20" = 17
)

conditional_power_plot_data <- do.call(
  rbind,
  lapply(names(interim_outcomes), function(outcome) {
    cp <- gsCPBinomialExact(
      ebUpdate,
      i = 1,
      x.i = interim_outcomes[[outcome]],
      ve = future_ve,
      binding = TRUE
    )
    data.frame(
      VE = cp$efficacy,
      conditional_power = cp$conditional_power,
      outcome = outcome
    )
  })
)
conditional_power_plot_data$outcome <- factor(
  conditional_power_plot_data$outcome,
  levels = names(interim_outcomes)
)

ggplot2::ggplot(
  conditional_power_plot_data,
  ggplot2::aes(x = VE, y = conditional_power, color = outcome)
) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::scale_x_continuous(
    breaks = seq(0, .9, by = .1),
    limits = c(0, .9)
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 1, by = .1),
    limits = c(0, 1),
    labels = function(z) paste0(round(100 * z), "%")
  ) +
  ggplot2::labs(
    x = "Assumed future VE / PE",
    y = "Exact conditional power",
    color = "Interim outcome",
    title = "Conditional Power by Future VE / PE",
    caption = paste(
      "Current boundary status is ignored; future futility stopping is enforced."
    )
  ) +
  ggplot2::theme_bw() +
  ggplot2::theme(legend.position = "bottom") +
  ggplot2::guides(color = ggplot2::guide_legend(nrow = 2, byrow = TRUE))

## -------------------------------------------------------
ciBinomialExact(x = 16, n = 78, ratio = ratio) |>
  lt() |>
  lt_format(columns = c("estimate", "conf.low", "conf.high"), decimals = 3)

## -------------------------------------------------------
illustrative_x <- c(9, 16)
repeated_ci <- repeatedCIBinomialExact(
  xx, n.I = c(20, 78), x = illustrative_x
)
sequential_ci <- sequentialCIBinomialExact(
  xx, n.I = c(20, 78), x = illustrative_x
)

rbind(
  transform(repeated_ci, Interval = "Repeated"),
  transform(sequential_ci, Interval = "Sequential")
) |>
  dplyr::select(Interval, dplyr::everything()) |>
  lt() |>
  lt_format(columns = c("estimate", "conf.low", "conf.high"), decimals = 3)

