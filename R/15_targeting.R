# Paper 2. Is screening directed at the women WHO prioritises?
#
# Replaces the constructed four-item risk score. Three layers, none of them
# invented here:
#   (1) age, which is how the WHO elimination target defines its population
#   (2) the four recognised risk factors, reported individually and never summed
#   (3) HIV serostatus, WHO's named priority group (separate script)

suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds")) |>
  filter(!is.na(screen), !is.na(w), w > 0, !is.na(agegrp))

des <- svydesign(~psu, strata = ~interaction(country, strata, drop = TRUE),
                 weights = ~w, data = p, nest = TRUE)
LAB <- c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")

cat("=============== 1. SCREENING BY AGE ===============\n")
a <- svyby(~screen, ~agegrp, des, svymean, na.rm = TRUE)
a <- a[a$agegrp %in% 1:7, ]
print(data.frame(age = LAB[a$agegrp], pct = round(100 * a$screen, 2),
                 se = round(100 * a$se, 2)), row.names = FALSE)

cat("\n=============== 2. HOW MUCH SCREENING GOES OUTSIDE THE TARGET AGE ===============\n")
cat("WHO defines its 70% target for women aged 30-49, screened at 35 and again at 45.\n\n")
scr <- p |> filter(screen == 1)
ov <- scr |> summarise(under30 = 100 * weighted.mean(age < 30, w))
cat(sprintf("Pooled: %.1f%% of all screening went to women under 30\n", ov$under30))

bycty <- scr |> group_by(country) |>
  summarise(under30 = 100 * weighted.mean(age < 30, w),
            n = n(), .groups = "drop") |> arrange(desc(under30))
print(as.data.frame(bycty |> transmute(Country = country,
      `% of screens to women <30` = round(under30, 1),
      `screened (n)` = n)), row.names = FALSE)

cat("\n--- coverage in the target band against screens spent outside it ---\n")
cov <- readRDS(file.path(B, "data/pooled/results.rds"))$cov |>
  mutate(country2 = country) |> group_by(country2) |>
  summarise(a3049 = mean(a3049), .groups = "drop")
cmp <- bycty |> left_join(cov, by = c("country" = "country2"))
print(as.data.frame(cmp |> transmute(Country = country,
      `coverage 30-49 (%)` = round(a3049, 1),
      `screens to <30 (%)` = round(under30, 1))), row.names = FALSE)
cat(sprintf("\nSpearman rho between the two: %.2f\n",
    cor(cmp$a3049, cmp$under30, method = "spearman", use = "complete.obs")))

cat("\n=============== 3. RISK FACTORS, REPORTED INDIVIDUALLY ===============\n")
cat("No composite index. Each factor is a separate comparison among women 30-49.\n\n")
d30 <- subset(des, age3049 == 1)
VARS <- c(debut16 = "First sex before age 16",
          part3   = "Three or more lifetime partners",
          parity5 = "Parity five or more",
          hormon  = "Current hormonal contraception")
rows <- lapply(names(VARS), function(v) {
  e <- svyby(as.formula(paste0("~screen")), as.formula(paste0("~", v)),
             d30, svymean, na.rm = TRUE)
  if (nrow(e) < 2) return(NULL)
  m <- svyglm(as.formula(paste0("screen ~ ", v,
        " + agef + educf + wealthf + urbf + cty")),
        design = subset(
          svydesign(~psu, strata = ~interaction(country, strata, drop = TRUE),
                    weights = ~w,
                    data = p |> mutate(cty = factor(paste(country, year)),
                                       wealthf = factor(wealth), educf = factor(educ),
                                       agef = factor(agegrp), urbf = factor(urban)),
                    nest = TRUE), age3049 == 1),
        family = quasipoisson())
  co <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  data.frame(Factor = VARS[[v]],
             `Exposed (%)`   = round(100 * e$screen[2], 1),
             `Unexposed (%)` = round(100 * e$screen[1], 1),
             `Adjusted PR`   = sprintf("%.2f (%.2f to %.2f)",
                                exp(co[v,1]), exp(ci[v,1]), exp(ci[v,2])),
             p = ifelse(co[v,4] < 0.001, "<0.001", sprintf("%.3f", co[v,4])),
             check.names = FALSE)
})
out <- bind_rows(rows)
print(out, row.names = FALSE)

saveRDS(list(age = a, outside = bycty, risk = out),
        file.path(B, "data/pooled/targeting.rds"))
write.csv(out, file.path(B, "out/tables/table_risk_individual.csv"), row.names = FALSE)
cat("\nsaved targeting.rds and table_risk_individual.csv\n")
