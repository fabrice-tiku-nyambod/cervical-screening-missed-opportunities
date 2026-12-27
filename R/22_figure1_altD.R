# Paper 2, Figure 1 (version 2). Four panels.
#   A  where every woman of reproductive age ends up: the missed opportunity
#   B  screening ranked by wealth against screening ranked by risk
#   C  screening by number of health-system contacts
#   D  the mechanism, in Cameroon
# Serif throughout. TIFF 600 dpi LZW is the submission master.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
  library(survey); library(scales); library(haven) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
R  <- readRDS(file.path(B, "data/pooled/results.rds"))
p  <- readRDS(file.path(B, "data/pooled/pooled_all.rds"))

th <- theme_minimal(base_size = 9, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.line = element_line(linewidth = .3, colour = "grey20"),
        axis.ticks = element_line(linewidth = .3, colour = "grey20"),
        plot.title = element_text(face = "bold", size = 10, hjust = 0),
        plot.subtitle = element_text(size = 7.6, colour = "grey30"),
        legend.position = "bottom", legend.key.size = unit(.35, "cm"),
        legend.margin = margin(0, 0, 0, 0))
INK <- "#1f3b57"; ACC <- "#b2432f"; MID <- "#c9a227"; GREY <- "grey60"

lab <- function(d) paste0(d$country,
        ifelse(d$country == "Kenya", paste0(" ", substr(d$year, 1, 4)), ""))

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
                      "Reached, not screened",
                      "Screened")))
A <- ggplot(A_dat, aes(x = factor(country, levels = rev(cc$country)),
                       y = pct, fill = k)) +
  geom_col(width = .72) +
  coord_flip() +
  scale_fill_manual(values = c("No contact with health services" = "grey80",
                               "Reached, not screened" = ACC,
                               "Screened" = INK), name = NULL) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, 0))) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(title = "A  Where women of reproductive age end up",
       subtitle = "all women aged 15-49, by country",
       x = NULL, y = NULL) + th

## ---- B. concentration on wealth against concentration on risk ----------
ci <- R$ci |> mutate(nm = lab(R$ci)) |> arrange(C_wealth)
ciL <- ci |> select(nm, Wealth = C_wealth, Risk = C_risk) |>
  pivot_longer(-nm, names_to = "k", values_to = "C")
B_ <- ggplot(ciL, aes(y = factor(nm, levels = ci$nm))) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = .4) +
  geom_segment(data = ci, aes(y = factor(nm, levels = ci$nm),
               yend = factor(nm, levels = ci$nm), x = C_risk, xend = C_wealth),
               colour = GREY, linewidth = .3, inherit.aes = FALSE) +
  geom_point(aes(x = C, colour = k, shape = k), size = 1.9) +
  scale_colour_manual(values = c(Wealth = INK, Risk = ACC), name = NULL) +
  scale_shape_manual(values = c(Wealth = 16, Risk = 17), name = NULL) +
  labs(title = "B  Who gets screened, ranked two ways",
       subtitle = "concentration index, women aged 30-49; positive means concentrated among those ranked higher",
       x = "Concentration index", y = NULL) + th

## ---- C. contact dose-response ------------------------------------------
dd <- p |> filter(!is.na(screen), !is.na(ncontact), !is.na(w), w > 0)
des <- svydesign(~psu, strata = ~interaction(country, strata, drop = TRUE),
                 weights = ~w, data = dd, nest = TRUE)
dr <- svyby(~screen, ~ncontact, des, svymean, na.rm = TRUE) |>
  mutate(lo = screen - 1.96 * se, hi = screen + 1.96 * se)
C_ <- ggplot(dr, aes(ncontact, 100 * screen)) +
  geom_errorbar(aes(ymin = 100 * lo, ymax = 100 * hi), width = .1,
                colour = INK, linewidth = .4) +
  geom_line(colour = INK, linewidth = .5) +
  geom_point(size = 2.2, colour = INK) +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(0, NA),
                     expand = expansion(c(0, .1))) +
  labs(title = "C  Screening by number of health-system contacts",
       subtitle = "pooled, 258,422 women in 15 countries",
       x = "Types of contact reported (0-3)", y = NULL) + th

## ---- D. the mechanism, Cameroon ----------------------------------------
cm <- zap_labels(readRDS(file.path(B, "data/cm2018_analysis.rds"))) |>
  filter(age3049 == 1)
dcm <- svydesign(~v021, strata = ~v022, weights = ~w, data = cm, nest = TRUE)
rk <- svyby(~riskA,  ~wealth, dcm, svymean, na.rm = TRUE)
sc <- svyby(~screen, ~wealth, dcm, svymean, na.rm = TRUE)
md <- data.frame(q = 1:5, risk = rk$riskA, risk_se = rk$se,
                 scr = 100 * sc$screen, scr_se = 100 * sc$se)
k <- max(md$risk) / max(md$scr)
D_ <- ggplot(md, aes(q)) +
  geom_ribbon(aes(ymin = risk - 1.96*risk_se, ymax = risk + 1.96*risk_se),
              fill = ACC, alpha = .13) +
  geom_line(aes(y = risk), colour = ACC, linewidth = .6) +
  geom_point(aes(y = risk), colour = ACC, size = 2) +
  geom_line(aes(y = scr * k), colour = INK, linewidth = .6) +
  geom_point(aes(y = scr * k), colour = INK, size = 2) +
  annotate("text", x = 1.1, y = md$risk[1] + .12, label = "risk factors",
           family = "serif", size = 2.6, colour = ACC, hjust = 0) +
  annotate("text", x = 3.5, y = md$scr[4]*k + .14, label = "ever screened",
           family = "serif", size = 2.6, colour = INK, hjust = 0) +
  scale_x_continuous(breaks = 1:5, labels = c("poorest","2","3","4","richest")) +
  scale_y_continuous(name = "Mean risk factors (0-4)",
                     sec.axis = sec_axis(~ . / k, name = "Ever screened (%)",
                                labels = label_percent(scale = 1))) +
  labs(title = "D  Risk and screening across the wealth distribution",
       subtitle = "Cameroon, women aged 30-49",
       x = "Household wealth quintile") +
  th + theme(axis.title.y.left  = element_text(colour = ACC, size = 7.5),
             axis.title.y.right = element_text(colour = INK, size = 7.5))

## ---- D2. inequity against coverage (alternative panel D) --------------
dsc <- R$ci |> mutate(nm = lab(R$ci)) |>
  left_join(R$cov |> mutate(nm = lab(R$cov)) |> select(nm, a3049), by = "nm") |>
  filter(!is.na(C_wealth), !is.na(a3049))
ct <- cor.test(dsc$a3049, dsc$C_wealth, method = "spearman", exact = FALSE)
D2 <- ggplot(dsc, aes(a3049, C_wealth)) +
  geom_smooth(method = "lm", se = TRUE, colour = GREY, fill = "grey88",
              linewidth = .4, formula = y ~ x) +
  geom_point(colour = INK, size = 1.9) +
  ggrepel::geom_text_repel(aes(label = nm), family = "serif", size = 2.1,
                           colour = "grey25", min.segment.length = .2,
                           segment.size = .2, max.overlaps = 20) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(title = "D  Inequity against coverage",
       subtitle = sprintf("Spearman rho = %.2f, %s", ct$estimate,
                   ifelse(ct$p.value < .001, "p < 0.001",
                          sprintf("p = %.3f", ct$p.value))),
       x = "Ever screened, women 30-49",
       y = "Concentration index on wealth") + th

fig <- (A | B_) / (C_ | D2)

dir.create(file.path(B, "figures"), showWarnings = FALSE)
ggsave(file.path(B, "figures/Figure1_altD.tiff"), fig, width = 10, height = 7.6,
       dpi = 600, compression = "lzw", device = "tiff", bg = "white")
ggsave(file.path(B, "figures/Figure1_altD.pdf"), fig, width = 10, height = 7.6,
       device = cairo_pdf)
ggsave(file.path(B, "figures/Figure1_altD.png"), fig, width = 10, height = 7.6,
       dpi = 300, bg = "white")
cat("Figure 1 ALT-D written: TIFF 600 dpi LZW, vector PDF, PNG.\n\n")
cat("Panel A, reached but not screened:\n")
print(cc |> transmute(country, screened = round(screened,1),
                      missed = round(missed,1), nocontact = round(nocontact,1)) |>
      head(6), row.names = FALSE)
