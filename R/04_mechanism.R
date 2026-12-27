# Why screening is anti-targeted: where the risk sits in the wealth distribution.
suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

mod <- haven::zap_labels(readRDS(
  "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening/data/cm2018_analysis.rds"))
des <- svydesign(~v021, strata = ~v022, weights = ~w, data = mod, nest = TRUE)
d30 <- subset(des, age3049 == 1)

cat("=============== RISK AND SCREENING ACROSS THE WEALTH DISTRIBUTION ===============\n")
cat("women aged 30-49\n\n")
a <- svyby(~riskA,  ~wealth, d30, svymean, na.rm = TRUE)
b <- svyby(~screen, ~wealth, d30, svymean, na.rm = TRUE)
out <- data.frame(
  wealth      = as.character(a$wealth),
  mean_risk   = round(a$riskA, 2),
  screened_pc = round(100 * b$screen, 2))
print(out, row.names = FALSE)

cat("\n--- each risk factor by wealth quintile, women 30-49 ---\n")
for (v in c("debut16", "part3", "parity5", "hormon")) {
  r <- svyby(as.formula(paste0("~", v)), ~wealth, d30, svymean, na.rm = TRUE)
  cat(sprintf("%-8s %s\n", v, paste(sprintf("%5.1f", 100 * r[[v]]), collapse = "  ")))
}
cat("         ", paste(sprintf("%5s", c("Q1", "Q2", "Q3", "Q4", "Q5")), collapse = "  "), "\n")

cat("\n--- HIV prevalence by wealth quintile ---\n")
hm <- mod |> filter(!is.na(hivpos), !is.na(hivwt), hivwt > 0)
hd <- svydesign(~v021, strata = ~v022, weights = ~hivwt, data = hm, nest = TRUE)
h  <- svyby(~hivpos, ~wealth, subset(hd, age3049 == 1), svymean, na.rm = TRUE)
print(data.frame(wealth = as.character(h$wealth),
                 hiv_pc = round(100 * h$hivpos, 2)), row.names = FALSE)

cat("\n--- correlation of risk with wealth, women 30-49 ---\n")
m <- svyglm(riskA ~ as.numeric(wealth), design = d30)
k <- suppressMessages(confint(m))
cat(sprintf("change in risk-factor count per wealth quintile: %.3f [%.3f, %.3f] p = %.3g\n",
            coef(m)[2], k[2, 1], k[2, 2], summary(m)$coefficients[2, 4]))
