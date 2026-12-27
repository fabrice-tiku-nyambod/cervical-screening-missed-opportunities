# Paper 2, Cameroon DHS 2018. Main analysis and sensitivity.
suppressPackageStartupMessages({ library(haven); library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

mod <- readRDS("C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening/data/cm2018_analysis.rds")
des <- svydesign(~v021, strata = ~v022, weights = ~w, data = mod, nest = TRUE)
d30 <- subset(des, age3049 == 1)

pc <- function(e) { ci <- confint(e) * 100
  sprintf("%5.2f%% [%5.2f-%5.2f]", coef(e) * 100, ci[1], ci[2]) }
P <- function(f, d = des) pc(svymean(as.formula(f), d, na.rm = TRUE))

cat("=============== 1. SCREENING COVERAGE, CORRECT DENOMINATOR ===============\n")
cat("s1226 is asked of all module respondents, so no cascade conditioning.\n")
cat("  ever screened, all women 15-49   ", P("~screen"), " n =", sum(!is.na(mod$screen)), "\n")
cat("  ever screened, women 30-49       ", P("~screen", d30), " n =", sum(!is.na(mod$screen[mod$age3049==1])), "\n")
cat("  screened within 5 y, 30-49 (WHO) ", P("~scr5", d30), "\n")
cat("  screened within 3 y, 30-49       ", P("~scr3", d30), "\n")
cat("\n  heard of cervical cancer         ", P("~heard"), "\n")
cat("  heard of a test | heard          ", P("~knows", subset(des, heard == 1)), "\n")

cat("\n=============== 2. WHAT THE SEPTEMBER CASCADE GOT WRONG ===============\n")
cat("Screened women who had never heard of cervical cancer: n =",
    sum(mod$screen == 1 & mod$heard == 0, na.rm = TRUE), "\n")
cat("Screened among those who never heard of the disease ",
    P("~screen", subset(des, heard == 0)), "\n")
cat("Screened among those who heard but were not told of a test",
    P("~screen", subset(des, heard == 1 & knows == 0)), "\n")
cat("Screened among those who knew of a test             ",
    P("~screen", subset(des, heard == 1 & knows == 1)), "\n")

cat("\n=============== 3. RESULT RETURN (s1228) ===============\n")
cat("Received a result | screened      ", P("~got_result", subset(des, screen == 1)), "\n")
cat("Abnormal | received a result      ", P("~abnormal", subset(des, screen == 1)), "\n")
cat("  raw counts s1228:\n"); print(table(mod$s1228, useNA = "no"))

cat("\n=============== 4. CONTACT WITH THE HEALTH SYSTEM ===============\n")
for (v in c("hivtest", "visit12", "modfp", "anc4", "facdel", "anycontact")) {
  cv <- svymean(as.formula(paste0("~", v)), des, na.rm = TRUE)
  sc <- svymean(~screen, subset(des, get(v) == 1), na.rm = TRUE)
  cat(sprintf("%-11s coverage %5.1f%%   screened among them %s\n",
              v, coef(cv) * 100, pc(sc)))
}
cat(sprintf("%-11s      -          screened among them %s\n", "NO contact",
    pc(svymean(~screen, subset(des, anycontact == 0), na.rm = TRUE))))
cat("  n with no contact =", sum(mod$anycontact == 0),
    "; screened among them (raw) =", sum(mod$anycontact == 0 & mod$screen == 1, na.rm = TRUE), "\n")
cat("\n  by NUMBER of contact types (0-3):\n")
print(svyby(~screen, ~ncontact, des, svymean, na.rm = TRUE))

cat("\n=============== 5. RISK FACTORS ===============\n")
cat("  screening by count of risk factors:\n")
print(svyby(~screen, ~nrisk, des, svymean, na.rm = TRUE))
for (v in c("debut16", "part3", "parity5", "hormon")) {
  a <- svymean(~screen, subset(des, get(v) == 1), na.rm = TRUE)
  b <- svymean(~screen, subset(des, get(v) == 0), na.rm = TRUE)
  cat(sprintf("%-8s  exposed %s   unexposed %s\n", v, pc(a), pc(b)))
}

cat("\n=============== 6. ADJUSTED PREVALENCE RATIOS ===============\n")
pr <- function(f, d, keep) {
  m <- svyglm(as.formula(f), design = d, family = quasipoisson())
  co <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  data.frame(term = keep, PR = round(exp(co[keep, 1]), 2),
             lo = round(exp(ci[keep, 1]), 2), hi = round(exp(ci[keep, 2]), 2),
             p = signif(co[keep, 4], 2), row.names = NULL)
}
keep <- c("debut16", "part3", "parity5", "hormon", "anycontact")
cat("\n-- unadjusted --\n")
print(pr("screen ~ debut16+part3+parity5+hormon+anycontact", des, keep))
cat("\n-- + age, education, wealth, residence, region --\n")
print(pr("screen ~ debut16+part3+parity5+hormon+anycontact+age+educ+wealth+urban+region", des, keep))
cat("\n-- restricted to women 30-49 --\n")
print(pr("screen ~ debut16+part3+parity5+hormon+anycontact+age+educ+wealth+urban+region", d30, keep))

cat("\n=============== 7. SENSITIVITY ===============\n")
cat("-- (a) outcome = screened within 5 years, women 30-49 --\n")
print(pr("scr5 ~ debut16+part3+parity5+hormon+anycontact+age+educ+wealth+urban+region", d30, keep))
cat("\n-- (b) hormonal contraception, alternative codings --\n")
mod2 <- mod |> mutate(
  hormon_b = as.integer(v312 %in% c(1, 3, 11, 2)),      # + IUD
  hormon_c = as.integer(v312 %in% c(1, 3)),             # pill + injection only
  hormon_d = as.integer(v312 %in% c(1, 3, 11, 16)))     # + emergency
d2 <- svydesign(~v021, strata = ~v022, weights = ~w, data = mod2, nest = TRUE)
for (h in c("hormon", "hormon_b", "hormon_c", "hormon_d")) {
  r <- pr(paste0("screen ~ debut16+part3+parity5+", h,
                 "+anycontact+age+educ+wealth+urban+region"), d2, h)
  cat(sprintf("  %-9s n = %5d  PR %.2f [%.2f-%.2f] p = %.3g\n",
              h, sum(mod2[[h]]), r$PR, r$lo, r$hi, r$p))
}
cat("\n-- (c) contact definition, alternatives --\n")
mod3 <- mod |> mutate(
  contact_b = as.integer(rowSums(cbind(hivtest, visit12, modfp, anc4), na.rm = TRUE) > 0),
  contact_c = ifelse(is.na(visit12), NA_integer_, visit12))
d3 <- svydesign(~v021, strata = ~v022, weights = ~w, data = mod3, nest = TRUE)
for (cv in c("anycontact", "contact_b", "contact_c")) {
  r <- pr(paste0("screen ~ debut16+part3+parity5+hormon+", cv,
                 "+age+educ+wealth+urban+region"), d3, cv)
  cat(sprintf("  %-11s PR %.2f [%.2f-%.2f] p = %.3g\n", cv, r$PR, r$lo, r$hi, r$p))
}
cat("\n-- (d) treating s1226 == 8 (don't know, n = 25) as screened --\n")
mod4 <- mod |> mutate(screen = ifelse(s1226 == 8, 1L, screen))
d4 <- svydesign(~v021, strata = ~v022, weights = ~w, data = mod4, nest = TRUE)
cat("  ever screened ", pc(svymean(~screen, d4, na.rm = TRUE)), "\n")
cat("\n-- (e) complete-case vs module respondents (1150 missing the module) --\n")
cat("  module non-response is", round(100 * 1150 / 14677, 1), "% of all women\n")

cat("\n=============== 8. REGION ===============\n")
rr <- svyby(~screen, ~region, des, svymean, na.rm = TRUE)
print(data.frame(region = as.character(rr$region), pct = round(100 * rr$screen, 2),
                 se = round(100 * rr$se, 2)) |> arrange(desc(pct)), row.names = FALSE)
