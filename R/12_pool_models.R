# Paper 2, multi-country. Pooled adjusted models.
# Country fixed effects throughout, so estimates are within-country.
suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds")) |>
  mutate(cty = factor(paste(country, year)),
         wealthf = factor(wealth), educf = factor(educ),
         agef = factor(agegrp), urbf = factor(urban)) |>
  filter(!is.na(screen), !is.na(w), w > 0)

# Each survey is self-weighting within itself. Pooling requires strata to be
# unique across surveys, so country is crossed into the strata identifier.
des <- svydesign(~psu, strata = ~interaction(cty, strata, drop = TRUE),
                 weights = ~w, data = p, nest = TRUE)
d30 <- subset(des, age3049 == 1)

pr <- function(d, rhs, keep, lab) {
  m <- svyglm(as.formula(paste("screen ~", rhs)), design = d, family = quasipoisson())
  co <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  k <- intersect(keep, rownames(co))
  data.frame(model = lab, term = k, PR = round(exp(co[k, 1]), 2),
             lo = round(exp(ci[k, 1]), 2), hi = round(exp(ci[k, 2]), 2),
             p = signif(co[k, 4], 2), row.names = NULL)
}

RISK <- c("debut16", "part3", "parity5", "hormon")
cat("=============== POOLED ADJUSTED PREVALENCE RATIOS ===============\n")
cat("All models include country fixed effects. n =", nrow(p), "\n\n")

cat("-- Model 1: risk factors only, women 30-49 --\n")
print(pr(d30, paste(c(RISK, "cty"), collapse = " + "), RISK, "risk only"), row.names = FALSE)

cat("\n-- Model 2: + age, education, wealth, residence --\n")
print(pr(d30, paste(c(RISK, "agef", "educf", "wealthf", "urbf", "cty"), collapse = " + "),
         RISK, "adjusted"), row.names = FALSE)

cat("\n-- Model 3: + health-system contact --\n")
print(pr(d30, paste(c(RISK, "anycontact", "agef", "educf", "wealthf", "urbf", "cty"),
                    collapse = " + "), c(RISK, "anycontact"), "full"), row.names = FALSE)

cat("\n-- Model 4: contact as a count (0-3), women 30-49 --\n")
print(pr(d30, paste(c("ncontact", RISK, "agef", "educf", "wealthf", "urbf", "cty"),
                    collapse = " + "), c("ncontact", RISK), "contact count"), row.names = FALSE)

cat("\n-- Model 5: all women 15-49 --\n")
print(pr(des, paste(c(RISK, "anycontact", "agef", "educf", "wealthf", "urbf", "cty"),
                    collapse = " + "), c(RISK, "anycontact"), "15-49"), row.names = FALSE)

cat("\n-- Model 6: wording sensitivity, full-module surveys only --\n")
dfm <- subset(d30, fullmodule)
print(pr(dfm, paste(c(RISK, "anycontact", "agef", "educf", "wealthf", "urbf", "cty"),
                    collapse = " + "), c(RISK, "anycontact"), "full module"), row.names = FALSE)

cat("\n=============== WEALTH GRADIENT, POOLED ===============\n")
m <- svyglm(screen ~ wealthf + agef + educf + urbf + cty, design = d30,
            family = quasipoisson())
co <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
k <- grep("^wealthf", rownames(co), value = TRUE)
print(data.frame(quintile = sub("wealthf", "Q", k), PR = round(exp(co[k, 1]), 2),
                 lo = round(exp(ci[k, 1]), 2), hi = round(exp(ci[k, 2]), 2),
                 p = signif(co[k, 4], 2)), row.names = FALSE)

cat("\n=============== RISK-FACTOR COUNT, POOLED ===============\n")
r <- svyby(~screen, ~nrisk, d30, svymean, na.rm = TRUE)
print(data.frame(nrisk = r$nrisk, pct = round(100 * r$screen, 2),
                 se = round(100 * r$se, 2)), row.names = FALSE)
mt <- svyglm(screen ~ nrisk + agef + educf + wealthf + urbf + cty,
             design = d30, family = quasipoisson())
cot <- summary(mt)$coefficients; cit <- suppressMessages(confint(mt))
cat(sprintf("\nPR per additional risk factor: %.3f [%.3f-%.3f] p = %.3g\n",
            exp(cot["nrisk", 1]), exp(cit["nrisk", 1]), exp(cit["nrisk", 2]),
            cot["nrisk", 4]))
