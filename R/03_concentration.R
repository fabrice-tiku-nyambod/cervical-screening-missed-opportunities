# Paper 2. Two additions.
#
# (1) Concentration indices. The equity literature on screening computes these
#     almost exclusively on wealth. The question here is different: how far is
#     screening concentrated on the women who are actually at risk? Ranking
#     women by risk rather than by living standards turns "screening does not
#     track risk" from a table of null ratios into one measured quantity.
#
# (2) Counterfactual arithmetic. Coverage if existing health-system contacts
#     converted to screening at a given rate.

suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

mod <- haven::zap_labels(readRDS("C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening/data/cm2018_analysis.rds"))

# ---------------------------------------------------------------- helpers ----
# Weighted fractional rank. Ties share the midpoint of the band of cumulative
# weight they jointly occupy, which is the standard treatment for a discrete
# ranking variable.
frank <- function(r, w) {
  r <- as.numeric(r); w <- as.numeric(w)
  o  <- order(r)
  rs <- r[o]; ws <- w[o]
  cw <- cumsum(ws) - ws
  W  <- sum(ws)
  R  <- numeric(length(r))
  for (v in unique(rs)) {
    k <- rs == v
    R[k] <- (min(cw[k]) + sum(ws[k]) / 2) / W
  }
  out <- numeric(length(r)); out[o] <- R; out
}

# Concentration index with a design-based standard error, via the convenient
# covariance regression of Kakwani, Wagstaff and van Doorslaer.
# For a binary outcome the index is bounded by the mean, so the Wagstaff
# normalisation C / (1 - mu) is also reported.
ci <- function(dat, y, rank, label) {
  d <- dat |> filter(!is.na(.data[[y]]), !is.na(.data[[rank]]))
  d$R  <- frank(as.numeric(d[[rank]]), d$w)
  d[[y]] <- as.numeric(d[[y]])
  mu   <- weighted.mean(d[[y]], d$w)
  s2R  <- sum(d$w * (d$R - weighted.mean(d$R, d$w))^2) / sum(d$w)
  d$lhs <- 2 * s2R * d[[y]] / mu
  des <- svydesign(~v021, strata = ~v022, weights = ~w, data = d, nest = TRUE)
  m   <- svyglm(lhs ~ R, design = des)
  est <- coef(m)[["R"]]; se <- sqrt(vcov(m)["R", "R"])
  data.frame(index = label, n = nrow(d), mean = round(100 * mu, 2),
             C = round(est, 4), lo = round(est - 1.96 * se, 4),
             hi = round(est + 1.96 * se, 4),
             p = signif(2 * pnorm(-abs(est / se)), 2),
             C_wagstaff = round(est / (1 - mu), 4), row.names = NULL)
}

cat("=============== CONCENTRATION INDICES, outcome = ever screened ===============\n")
cat("C > 0 means screening is concentrated among women ranked HIGHER on the\n")
cat("ranking variable. C = 0 means screening is distributed independently of it.\n\n")

res <- bind_rows(
  ci(mod, "screen", "v190",  "Wealth quintile (the standard index)"),
  ci(mod, "screen", "v106",  "Education"),
  ci(mod, "screen", "riskA", "RISK: behavioural and reproductive (0-4)"),
  ci(mod, "screen", "riskB", "RISK: + age band"),
  ci(mod |> filter(!is.na(riskC)), "screen", "riskC", "RISK: + HIV serostatus"),
  ci(mod, "screen", "ncontact", "Health-system contacts (0-3)"))
print(res, row.names = FALSE)

cat("\n-- restricted to women aged 30-49 --\n")
m30 <- mod |> filter(age3049 == 1)
print(bind_rows(
  ci(m30, "screen", "v190",  "Wealth quintile"),
  ci(m30, "screen", "riskA", "RISK: behavioural and reproductive"),
  ci(m30, "screen", "riskB", "RISK: + age band"),
  ci(m30, "screen", "ncontact", "Health-system contacts")), row.names = FALSE)

# ---------------------------------------------------- HIV as a risk group ----
cat("\n=============== SCREENING BY HIV SEROSTATUS ===============\n")
cat("WHO names women living with HIV a priority group for cervical screening.\n")
hm  <- mod |> filter(!is.na(hivpos), !is.na(hivwt), hivwt > 0)
hd  <- svydesign(~v021, strata = ~v022, weights = ~hivwt, data = hm, nest = TRUE)
pc  <- function(e) { k <- confint(e) * 100
  sprintf("%5.2f%% [%5.2f-%5.2f]", coef(e) * 100, k[1], k[2]) }
cat("HIV-positive women screened ", pc(svymean(~screen, subset(hd, hivpos == 1), na.rm = TRUE)),
    " n =", sum(hm$hivpos == 1), "\n")
cat("HIV-negative women screened ", pc(svymean(~screen, subset(hd, hivpos == 0), na.rm = TRUE)),
    " n =", sum(hm$hivpos == 0), "\n")
mh <- svyglm(screen ~ hivpos + age + educ + wealth + urban + region,
             design = hd, family = quasipoisson())
k  <- suppressMessages(confint(mh))
cat(sprintf("adjusted PR for HIV-positive: %.2f [%.2f-%.2f] p = %.3g\n",
    exp(coef(mh)[["hivpos"]]), exp(k["hivpos", 1]), exp(k["hivpos", 2]),
    summary(mh)$coefficients["hivpos", 4]))

# --------------------------------------------------------- counterfactual ----
cat("\n=============== COUNTERFACTUAL: CONVERTING EXISTING CONTACTS ===============\n")
des <- svydesign(~v021, strata = ~v022, weights = ~w, data = mod, nest = TRUE)
cur <- coef(svymean(~screen, des, na.rm = TRUE))

scn <- function(cvar, lab) {
  p    <- coef(svymean(as.formula(paste0("~", cvar)), des, na.rm = TRUE))
  base <- coef(svymean(~screen, subset(des, get(cvar) == 0), na.rm = TRUE))
  cv   <- coef(svymean(~screen, subset(des, get(cvar) == 1), na.rm = TRUE))
  cat(sprintf("\n%s\n  coverage %.1f%%, current conversion %.2f%%\n", lab, 100 * p, 100 * cv))
  for (r in c(0.10, 0.20, 0.50, 0.70)) {
    cat(sprintf("   if %2.0f%% of these contacts screened -> national coverage %5.1f%%\n",
                100 * r, 100 * (p * r + (1 - p) * base)))
  }
  need <- (0.70 - (1 - p) * base) / p
  cat(sprintf("   conversion needed to reach the WHO 70%% target: %.0f%%%s\n",
              100 * need, ifelse(need > 1, "  (not reachable through this contact alone)", "")))
}
cat(sprintf("Current national coverage: %.2f%%\n", 100 * cur))
scn("anycontact", "ANY contact (HIV test, facility visit, or modern contraception)")
scn("anc4", "Antenatal care, 4 or more visits")
scn("visit12", "Health facility visit in the last 12 months")

cat("\n--- how many women are reached but not screened ---\n")
n_contact <- coef(svymean(~anycontact, des, na.rm = TRUE))
conv      <- coef(svymean(~screen, subset(des, anycontact == 1), na.rm = TRUE))
cat(sprintf("%.1f%% of women reached the health system\n", 100 * n_contact))
cat(sprintf("%.1f%% of those were NOT screened\n", 100 * (1 - conv)))
cat(sprintf("that is %.1f%% of all women of reproductive age: reached, and missed\n",
            100 * n_contact * (1 - conv)))
