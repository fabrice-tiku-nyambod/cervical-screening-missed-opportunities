# Paper 2, Figure 1 (version 4). The constructed risk score is gone.
#   A  where every woman of reproductive age ends up
#   B  what screening is associated with: risk factors against wealth
#   C  screening by number of health-system contacts
#   D  screening by age, against the band WHO targets

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
  library(survey); library(scales) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
R <- readRDS(file.path(B, "data/pooled/results.rds"))
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds")) |>
  filter(!is.na(screen), !is.na(w), w > 0)

th <- theme_minimal(base_size = 9, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.line = element_line(linewidth = .3, colour = "grey20"),
        axis.ticks = element_line(linewidth = .3, colour = "grey20"),
        plot.title = element_text(face = "bold", size = 10, hjust = 0),
        plot.subtitle = element_text(size = 7.6, colour = "grey30"),
        legend.position = "bottom", legend.key.size = unit(.35, "cm"))
INK <- "#1f3b57"; ACC <- "#b2432f"; GREY <- "grey60"

## ---- A. where every woman of reproductive age ends up -------------------
cc <- R$contact |>
  mutate(screened  = contact_pc * conv_pc / 100 +
                     (100 - contact_pc) * nocontact_pc / 100,
         missed    = contact_pc * (1 - conv_pc / 100),
         nocontact = (100 - contact_pc) * (1 - nocontact_pc / 100)) |>
  arrange(desc(missed))
A_dat <- cc |> select(country, screened, missed, nocontact) |>
  pivot_longer(-country, names_to = "k", values_to = "pct") |>
  mutate(k = factor(k, levels = c("nocontact", "missed", "screened"),
           labels = c("No contact with health services",
                      "Reached, not screened", "Screened")))
A <- ggplot(A_dat, aes(factor(country, levels = rev(cc$country)), pct, fill = k)) +
  geom_col(width = .72) + coord_flip() +
  scale_fill_manual(values = c("No contact with health services" = "grey80",
                               "Reached, not screened" = ACC,
                               "Screened" = INK), name = NULL) +
  scale_y_continuous(labels = label_percent(scale = 1), expand = expansion(c(0, 0))) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(title = "A  Where women of reproductive age end up",
       subtitle = "all women aged 15-49, by country", x = NULL, y = NULL) + th

## ---- B. what screening is associated with -------------------------------
pm <- p |> mutate(cty = factor(paste(country, year)), wealthf = factor(wealth),
                  educf = factor(educ), agef = factor(agegrp), urbf = factor(urban))
dm <- subset(svydesign(~psu, strata = ~interaction(country, strata, drop = TRUE),
                       weights = ~w, data = pm, nest = TRUE), age3049 == 1)
grab <- function(m, term, label, grp) {
  co <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  data.frame(label = label, grp = grp, pr = exp(co[term, 1]),
             lo = exp(ci[term, 1]), hi = exp(ci[term, 2]))
}
RISK <- c(debut16 = "First sex before 16", part3 = "3+ lifetime partners",
          parity5 = "Parity 5 or more", hormon = "Hormonal contraception")
fr <- bind_rows(lapply(names(RISK), function(v) {
  m <- svyglm(as.formula(paste0("screen ~ ", v,
       " + agef + educf + wealthf + urbf + cty")), design = dm, family = quasipoisson())
  grab(m, v, RISK[[v]], "Cervical cancer risk factor")
}))
mw <- svyglm(screen ~ wealthf + agef + educf + urbf + cty, design = dm,
             family = quasipoisson())
fw <- bind_rows(lapply(2:5, function(q)
  grab(mw, paste0("wealthf", q),
       c("2nd","Middle","4th","Richest")[q-1], "Wealth quintile vs poorest")))
mc <- svyglm(screen ~ visit12 + agef + educf + wealthf + urbf + cty,
             design = dm, family = quasipoisson())
fc <- grab(mc, "visit12", "Facility visit, 12 months", "Health-system contact")
fo <- bind_rows(fr, fw, fc) |>
  mutate(grp = factor(grp, levels = c("Cervical cancer risk factor",
                                      "Wealth quintile vs poorest",
                                      "Health-system contact")),
         label = factor(label, levels = rev(label)))
B_ <- ggplot(fo, aes(pr, label, colour = grp)) +
  geom_vline(xintercept = 1, colour = "grey35", linewidth = .4) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = .16, linewidth = .4) +
  geom_point(size = 2) +
  scale_x_log10(breaks = c(0.8, 1, 1.5, 2, 3)) +
  scale_colour_manual(values = c(ACC, INK, "#4f7a52"), name = NULL) +
  guides(colour = guide_legend(nrow = 3)) +
  labs(title = "B  What screening is associated with",
       subtitle = "adjusted prevalence ratios, women aged 30-49, survey fixed effects",
       x = "Prevalence ratio (log scale)", y = NULL) + th

## ---- C. contact dose-response -------------------------------------------
des <- svydesign(~psu, strata = ~interaction(country, strata, drop = TRUE),
                 weights = ~w, data = p, nest = TRUE)
dr <- svyby(~screen, ~ncontact, des, svymean, na.rm = TRUE) |>
  mutate(lo = screen - 1.96 * se, hi = screen + 1.96 * se)
C_ <- ggplot(dr, aes(ncontact, 100 * screen)) +
  geom_errorbar(aes(ymin = 100 * lo, ymax = 100 * hi), width = .1,
                colour = INK, linewidth = .4) +
  geom_line(colour = INK, linewidth = .5) + geom_point(size = 2.2, colour = INK) +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(0, NA),
                     expand = expansion(c(0, .1))) +
  labs(title = "C  Screening by number of health-system contacts",
       subtitle = "pooled, 258,422 women in 15 countries",
       x = "Types of contact reported (0-3)", y = NULL) + th

## ---- D. screening by age ------------------------------------------------
ag <- svyby(~screen, ~agegrp, des, svymean, na.rm = TRUE)
ag <- ag[ag$agegrp %in% 1:7, ]
LAB <- c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")
ag$lab <- factor(LAB[ag$agegrp], levels = LAB)
ag$who <- ifelse(ag$agegrp >= 4, "WHO target band (30-49)", "Outside target band")
D_ <- ggplot(ag, aes(lab, 100 * screen, fill = who)) +
  geom_col(width = .68) +
  geom_errorbar(aes(ymin = 100*(screen-1.96*se), ymax = 100*(screen+1.96*se)),
                width = .14, linewidth = .35) +
  scale_fill_manual(values = c("WHO target band (30-49)" = INK,
                               "Outside target band" = "grey72"), name = NULL) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, .12))) +
  labs(title = "D  Screening by age",
       subtitle = "31.4% of all screening went to women outside the target band",
       x = NULL, y = NULL) + th

fig <- (A | B_) / (C_ | D_)
ggsave(file.path(B, "figures/Figure1.tiff"), fig, width = 10, height = 7.8,
       dpi = 600, compression = "lzw", device = "tiff", bg = "white")
ggsave(file.path(B, "figures/Figure1.pdf"), fig, width = 10, height = 7.8, device = cairo_pdf)
ggsave(file.path(B, "figures/Figure1.png"), fig, width = 10, height = 7.8, dpi = 300, bg = "white")
cat("Figure 1 v4 written (risk score removed).\n\n")
print(fo |> transmute(grp, label, PR = round(pr,2),
                      CI = sprintf("%.2f-%.2f", lo, hi)), row.names = FALSE)
