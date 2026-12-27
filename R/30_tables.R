# Paper 2. Build the manuscript tables as tidy CSVs for the Word builder.
suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
R <- readRDS(file.path(B, "data/pooled/results.rds"))
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds"))
dir.create(file.path(B, "out/tables"), showWarnings = FALSE, recursive = TRUE)
W <- function(d, f) write.csv(d, file.path(B, "out/tables", f), row.names = FALSE, na = "")

nm <- function(d) paste0(d$country, ifelse(d$country == "Kenya",
                                           paste0(" ", substr(d$year, 1, 4)), ""))

## Table 1. Surveys and screening coverage -------------------------------
t1 <- R$cov |> mutate(Country = nm(R$cov)) |>
  select(Country, Year = year, Women = n,
         `Ever screened, 15-49 (%)` = all1549,
         `Ever screened, 30-49 (%)` = a3049) |>
  arrange(desc(`Ever screened, 30-49 (%)`))
tot <- p |> filter(!is.na(screen)) |> nrow()
W(t1, "table1_surveys.csv")
cat("Table 1:", nrow(t1), "surveys,", format(tot, big.mark = ","), "women with screening status\n")

## Table 2. Concentration indices ----------------------------------------
fmt <- function(e, lo, hi) ifelse(is.na(e), "",
  sprintf("%.3f (%.3f to %.3f)", e, lo, hi))
sii <- readRDS(file.path(B, "data/pooled/slope_index.rds"))
fmt1 <- function(e, lo, hi) ifelse(is.na(e), "",
  sprintf("%.1f (%.1f to %.1f)", e, lo, hi))
t2 <- R$ci |> mutate(Country = nm(R$ci)) |>
  left_join(sii, by = c("country", "year")) |>
  transmute(Country,
            Module = ifelse(fullmodule, "Long", "V484B"),
            `C, wealth (95% CI)`   = fmt(C_wealth, wlo, whi),
            `SII, wealth, pp (95% CI)` = fmt1(SII_wealth, Wlo, Whi),
            `C, risk (95% CI)`     = fmt(C_risk, rlo, rhi),
            `SII, risk, pp (95% CI)`   = fmt1(SII_risk, Rlo, Rhi)) |>
  arrange(desc(as.numeric(substr(`SII, wealth, pp (95% CI)`, 1, 5))))
W(t2, "table2_concentration.csv")
cat("Table 2:", nrow(t2), "rows\n")

## Table 3. Contact and conversion ---------------------------------------
t3 <- R$contact |>
  transmute(Country = country,
            `Any contact (%)` = contact_pc,
            `Screened among those with contact (%)` = conv_pc,
            `Screened among those without (%)` = nocontact_pc,
            `Reached and not screened (%)` = reached_missed) |>
  arrange(desc(`Reached and not screened (%)`))
W(t3, "table3_contact.csv")
cat("Table 3:", nrow(t3), "rows\n")

## Table 4. Pooled adjusted prevalence ratios -----------------------------
pp <- p |> mutate(cty = factor(paste(country, year)), wealthf = factor(wealth),
                  educf = factor(educ), agef = factor(agegrp), urbf = factor(urban)) |>
  filter(!is.na(screen), !is.na(w), w > 0)
des <- svydesign(~psu, strata = ~interaction(cty, strata, drop = TRUE),
                 weights = ~w, data = pp, nest = TRUE)
d30 <- subset(des, age3049 == 1)

row <- function(m, term, label) {
  co <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  if (!term %in% rownames(co)) return(NULL)
  data.frame(Variable = label,
             PR = sprintf("%.2f (%.2f to %.2f)", exp(co[term,1]),
                          exp(ci[term,1]), exp(ci[term,2])),
             p = ifelse(co[term,4] < 0.001, "<0.001", sprintf("%.3f", co[term,4])))
}
RISK <- c("debut16","part3","parity5","hormon")
LAB  <- c("First sex before age 16","Three or more lifetime partners",
          "Parity five or more","Current hormonal contraception")

m_un  <- svyglm(screen ~ debut16+part3+parity5+hormon+cty, design=d30, family=quasipoisson())
m_adj <- svyglm(screen ~ debut16+part3+parity5+hormon+anycontact+agef+educf+wealthf+urbf+cty,
                design=d30, family=quasipoisson())
m_w   <- svyglm(screen ~ wealthf+agef+educf+urbf+cty, design=d30, family=quasipoisson())

a <- bind_rows(lapply(seq_along(RISK), function(i) row(m_un,  RISK[i], LAB[i])))
b <- bind_rows(lapply(seq_along(RISK), function(i) row(m_adj, RISK[i], LAB[i])))
t4 <- data.frame(Variable = a$Variable,
                 `Unadjusted PR (95% CI)` = a$PR, `p ` = a$p,
                 `Adjusted PR (95% CI)` = b$PR, `p` = b$p, check.names = FALSE)
cont <- row(m_adj, "anycontact", "Any health-system contact")
t4 <- bind_rows(t4, data.frame(Variable = cont$Variable,
                 `Unadjusted PR (95% CI)` = "", `p ` = "",
                 `Adjusted PR (95% CI)` = cont$PR, `p` = cont$p, check.names = FALSE))
wq <- bind_rows(lapply(2:5, function(q)
  row(m_w, paste0("wealthf", q), paste0("Wealth quintile ", q, " vs poorest"))))
t4 <- bind_rows(t4, data.frame(Variable = wq$Variable,
                 `Unadjusted PR (95% CI)` = "", `p ` = "",
                 `Adjusted PR (95% CI)` = wq$PR, `p` = wq$p, check.names = FALSE))
W(t4, "table4_models.csv")
cat("Table 4:", nrow(t4), "rows\n")
print(t4, row.names = FALSE)
