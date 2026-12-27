# Paper 2, multi-country. Is screening allocated by risk or by contact?
suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

p <- readRDS("C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening/data/pooled/pooled_all.rds") |>
  mutate(riskA = nrisk, riskB = nrisk + agerisk)

frank <- function(r, w) {
  o <- order(r); rs <- r[o]; ws <- w[o]
  cw <- cumsum(ws) - ws; W <- sum(ws); R <- numeric(length(r))
  for (v in unique(rs)) { k <- rs == v; R[k] <- (min(cw[k]) + sum(ws[k]) / 2) / W }
  out <- numeric(length(r)); out[o] <- R; out
}

ci1 <- function(d, y, rank) {
  d <- d |> filter(!is.na(.data[[y]]), !is.na(.data[[rank]]), !is.na(w), w > 0)
  if (nrow(d) < 100 || length(unique(d[[rank]])) < 2) return(NULL)
  mu <- weighted.mean(d[[y]], d$w); if (mu <= 0) return(NULL)
  d$R <- frank(d[[rank]], d$w)
  s2 <- sum(d$w * (d$R - weighted.mean(d$R, d$w))^2) / sum(d$w)
  d$lhs <- 2 * s2 * d[[y]] / mu
  des <- svydesign(~psu, strata = ~strata, weights = ~w, data = d, nest = TRUE)
  m <- try(svyglm(lhs ~ R, design = des), silent = TRUE)
  if (inherits(m, "try-error")) return(NULL)
  e <- coef(m)[["R"]]; s <- sqrt(vcov(m)["R", "R"])
  data.frame(C = round(e, 3), lo = round(e - 1.96 * s, 3),
             hi = round(e + 1.96 * s, 3), p = signif(2 * pnorm(-abs(e / s)), 2))
}

cat("=============== SCREENING COVERAGE BY COUNTRY ===============\n")
cov <- p |> filter(!is.na(screen), !is.na(w), w > 0) |> group_by(country, year) |>
  group_modify(~{
    d <- svydesign(~psu, strata = ~strata, weights = ~w, data = .x, nest = TRUE)
    a <- svymean(~screen, d, na.rm = TRUE)
    b <- svymean(~screen, subset(d, age3049 == 1), na.rm = TRUE)
    tibble(n = nrow(.x), all1549 = round(100 * coef(a), 2),
           a3049 = round(100 * coef(b), 2))
  }) |> ungroup() |> arrange(desc(a3049))
print(as.data.frame(cov), row.names = FALSE)

cat("\n=============== CONCENTRATION INDICES BY COUNTRY, women 30-49 ===============\n")
cat("C on WEALTH vs C on RISK. The comparison is the point.\n\n")
out <- p |> filter(age3049 == 1) |> group_by(country, year, fullmodule) |>
  group_modify(~{
    w1 <- ci1(.x, "screen", "wealth"); r1 <- ci1(.x, "screen", "riskA")
    c1 <- ci1(.x, "screen", "ncontact")
    tibble(
      C_wealth = if (is.null(w1)) NA else w1$C,
      wlo = if (is.null(w1)) NA else w1$lo, whi = if (is.null(w1)) NA else w1$hi,
      C_risk = if (is.null(r1)) NA else r1$C,
      rlo = if (is.null(r1)) NA else r1$lo, rhi = if (is.null(r1)) NA else r1$hi,
      rp  = if (is.null(r1)) NA else r1$p,
      C_contact = if (is.null(c1)) NA else c1$C)
  }) |> ungroup() |> arrange(desc(C_wealth))
print(as.data.frame(out), row.names = FALSE)

cat("\n--- summary across countries ---\n")
cat("countries with C_wealth > 0:", sum(out$C_wealth > 0, na.rm = TRUE),
    "of", sum(!is.na(out$C_wealth)), "\n")
cat("countries with C_risk <= 0 :", sum(out$C_risk <= 0, na.rm = TRUE),
    "of", sum(!is.na(out$C_risk)), "\n")
cat("median C_wealth:", round(median(out$C_wealth, na.rm = TRUE), 3),
    "  median C_risk:", round(median(out$C_risk, na.rm = TRUE), 3), "\n")
cat("\nrestricted to full-module surveys (wording sensitivity):\n")
f <- out |> filter(fullmodule)
cat("  median C_wealth:", round(median(f$C_wealth, na.rm = TRUE), 3),
    "  median C_risk:", round(median(f$C_risk, na.rm = TRUE), 3), "\n")

cat("\n=============== CONTACT AND CONVERSION BY COUNTRY ===============\n")
cc <- p |> filter(!is.na(screen), !is.na(w), w > 0) |> group_by(country) |>
  group_modify(~{
    d <- svydesign(~psu, strata = ~strata, weights = ~w, data = .x, nest = TRUE)
    pc <- coef(svymean(~anycontact, d, na.rm = TRUE))
    cv <- coef(svymean(~screen, subset(d, anycontact == 1), na.rm = TRUE))
    nc <- coef(svymean(~screen, subset(d, anycontact == 0), na.rm = TRUE))
    tibble(contact_pc = round(100 * pc, 1), conv_pc = round(100 * cv, 2),
           nocontact_pc = round(100 * nc, 2),
           reached_missed = round(100 * pc * (1 - cv), 1))
  }) |> ungroup() |> arrange(desc(reached_missed))
print(as.data.frame(cc), row.names = FALSE)

saveRDS(list(cov = cov, ci = out, contact = cc),
        "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening/data/pooled/results.rds")
cat("\nsaved\n")
