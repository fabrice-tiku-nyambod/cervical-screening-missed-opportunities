# Paper 2. Absolute inequality: the slope index of inequality (SII).
#
# The concentration index is a relative measure, and a relative measure can look
# equitable where almost nobody is screened simply because small numbers divide
# into small numbers. The SII gives the absolute difference in screening, in
# percentage points, between the hypothetical top and bottom of the wealth
# distribution, and is reported alongside.
#
# SII is the coefficient on the weighted fractional rank in a linear model of
# the outcome. RII is the ratio form, fitted on the log scale.

suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds")) |>
  mutate(riskA = nrisk)

frank <- function(r, w) {
  r <- as.numeric(r); w <- as.numeric(w)
  o <- order(r); rs <- r[o]; ws <- w[o]
  cw <- cumsum(ws) - ws; W <- sum(ws); R <- numeric(length(r))
  for (v in unique(rs)) { k <- rs == v; R[k] <- (min(cw[k]) + sum(ws[k]) / 2) / W }
  out <- numeric(length(r)); out[o] <- R; out
}

idx <- function(d, y, rank) {
  d <- d |> filter(!is.na(.data[[y]]), !is.na(.data[[rank]]), !is.na(w), w > 0)
  if (nrow(d) < 100 || length(unique(d[[rank]])) < 2) return(NULL)
  d$R <- frank(d[[rank]], d$w)
  d$Y <- as.numeric(d[[y]])
  des <- svydesign(~psu, strata = ~strata, weights = ~w, data = d, nest = TRUE)
  # SII: absolute, in percentage points.
  ms <- try(svyglm(Y ~ R, design = des), silent = TRUE)
  if (inherits(ms, "try-error")) return(NULL)
  cs <- summary(ms)$coefficients
  sii <- 100 * cs["R", 1]; sii_se <- 100 * cs["R", 2]
  # RII: relative, from a Poisson fit on the same rank.
  mr <- try(svyglm(Y ~ R, design = des, family = quasipoisson()), silent = TRUE)
  rii <- if (inherits(mr, "try-error")) NA else exp(coef(mr)[["R"]])
  data.frame(SII = round(sii, 1),
             SII_lo = round(sii - 1.96 * sii_se, 1),
             SII_hi = round(sii + 1.96 * sii_se, 1),
             SII_p  = signif(cs["R", 4], 2),
             RII = round(rii, 2))
}

cat("=============== ABSOLUTE AND RELATIVE INEQUALITY, women 30-49 ===============\n")
cat("SII: percentage-point difference in screening between the top and bottom\n")
cat("of the ranking distribution. RII: the ratio across the same range.\n\n")

out <- p |> filter(age3049 == 1) |> group_by(country, year) |>
  group_modify(~{
    w1 <- idx(.x, "screen", "wealth")
    r1 <- idx(.x, "screen", "riskA")
    tibble(
      SII_wealth = if (is.null(w1)) NA else w1$SII,
      Wlo = if (is.null(w1)) NA else w1$SII_lo,
      Whi = if (is.null(w1)) NA else w1$SII_hi,
      RII_wealth = if (is.null(w1)) NA else w1$RII,
      SII_risk = if (is.null(r1)) NA else r1$SII,
      Rlo = if (is.null(r1)) NA else r1$SII_lo,
      Rhi = if (is.null(r1)) NA else r1$SII_hi)
  }) |> ungroup()

cov <- readRDS(file.path(B, "data/pooled/results.rds"))$cov |>
  select(country, year, a3049)
out <- out |> left_join(cov, by = c("country", "year")) |> arrange(desc(SII_wealth))
print(as.data.frame(out), row.names = FALSE)

cat("\n--- the point of reporting both ---\n")
hi <- out |> slice_max(a3049, n = 2); lo <- out |> slice_min(a3049, n = 2)
for (r in list(hi, lo)) for (i in seq_len(nrow(r)))
  cat(sprintf("%-14s coverage %5.1f%%  SII %5.1f pp  RII %5.2f\n",
              r$country[i], r$a3049[i], r$SII_wealth[i], r$RII_wealth[i]))

cat("\nmedian SII on wealth:", round(median(out$SII_wealth, na.rm = TRUE), 1), "pp\n")
cat("median SII on risk  :", round(median(out$SII_risk, na.rm = TRUE), 1), "pp\n")
cat("surveys with SII_wealth > 0:", sum(out$SII_wealth > 0, na.rm = TRUE),
    "of", sum(!is.na(out$SII_wealth)), "\n")
cat("surveys with SII_risk <= 0 :", sum(out$SII_risk <= 0, na.rm = TRUE),
    "of", sum(!is.na(out$SII_risk)), "\n")

saveRDS(out, file.path(B, "data/pooled/slope_index.rds"))
cat("\nsaved slope_index.rds\n")
