# Paper 2, Figure 1. Four panels, the core result.
# Serif throughout. TIFF at 600 dpi with LZW, vector PDF alongside.
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
  library(survey); library(scales) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
R <- readRDS(file.path(B, "data/pooled/results.rds"))
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds"))

th <- theme_minimal(base_size = 9, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.line = element_line(linewidth = .3, colour = "grey20"),
        axis.ticks = element_line(linewidth = .3, colour = "grey20"),
        plot.title = element_text(face = "bold", size = 10, hjust = 0),
        plot.subtitle = element_text(size = 8, colour = "grey30"),
        legend.position = "bottom", legend.key.size = unit(.35, "cm"))
INK <- "#1f3b57"; ACC <- "#b2432f"; GREY <- "grey55"

lab <- function(d) paste0(d$country, ifelse(d$country == "Kenya",
                                            paste0(" ", substr(d$year, 1, 4)), ""))

## -- A. coverage by country, women 30-49 --------------------------------
cv <- R$cov |> mutate(nm = lab(R$cov)) |> arrange(a3049)
A <- ggplot(cv, aes(x = factor(nm, levels = nm), y = a3049)) +
  geom_col(fill = INK, width = .68) +
  geom_hline(yintercept = 70, linetype = "22", colour = ACC, linewidth = .4) +
  annotate("text", x = 3.0, y = 68.5, label = "WHO target 70%", family = "serif",
           size = 2.5, colour = ACC, hjust = 1) +
  coord_flip() +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(0, 75),
                     expand = expansion(c(0, .02))) +
  labs(title = "A  Ever screened, women aged 30-49", x = NULL, y = NULL) + th

## -- B. concentration on wealth vs on risk ------------------------------
ci <- R$ci |> mutate(nm = lab(R$ci)) |> arrange(C_wealth)
ciL <- ci |> select(nm, Wealth = C_wealth, Risk = C_risk) |>
  pivot_longer(-nm, names_to = "k", values_to = "C")
B_ <- ggplot(ciL, aes(y = factor(nm, levels = ci$nm))) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = .4) +
  geom_segment(data = ci, aes(y = factor(nm, levels = ci$nm), yend = factor(nm, levels = ci$nm),
                              x = C_risk, xend = C_wealth),
               colour = GREY, linewidth = .3, inherit.aes = FALSE) +
  geom_point(aes(x = C, colour = k, shape = k), size = 1.9) +
  scale_colour_manual(values = c(Wealth = INK, Risk = ACC), name = NULL) +
  scale_shape_manual(values = c(Wealth = 16, Risk = 17), name = NULL) +
  labs(title = "B  Concentration index for being screened",
       subtitle = "positive: concentrated among the wealthier, or the higher-risk",
       x = "Concentration index", y = NULL) + th

## -- C. contact dose-response, pooled -----------------------------------
dd <- p |> filter(!is.na(screen), !is.na(ncontact), !is.na(w), w > 0)
des <- svydesign(~psu, strata = ~interaction(country, strata), weights = ~w,
                 data = dd, nest = TRUE)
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
       subtitle = "pooled across 15 countries, 258,422 women",
       x = "Types of contact reported (0-3)", y = NULL) + th

## -- D. mechanism: risk and screening across the wealth distribution ----
cm <- haven::zap_labels(readRDS(file.path(B, "data/cm2018_analysis.rds"))) |>
  filter(age3049 == 1)
dcm <- svydesign(~v021, strata = ~v022, weights = ~w, data = cm, nest = TRUE)
rk <- svyby(~riskA,  ~wealth, dcm, svymean, na.rm = TRUE)
sc <- svyby(~screen, ~wealth, dcm, svymean, na.rm = TRUE)
md <- data.frame(q = 1:5,
                 risk = rk$riskA, risk_se = rk$se,
                 scr  = 100 * sc$screen, scr_se = 100 * sc$se)
# Screening is put on the risk scale so both series share one axis.
k <- max(md$risk) / max(md$scr)
D_ <- ggplot(md, aes(q)) +
  geom_ribbon(aes(ymin = risk - 1.96 * risk_se, ymax = risk + 1.96 * risk_se),
              fill = ACC, alpha = .13) +
  geom_line(aes(y = risk), colour = ACC, linewidth = .6) +
  geom_point(aes(y = risk), colour = ACC, size = 2) +
  geom_line(aes(y = scr * k), colour = INK, linewidth = .6) +
  geom_point(aes(y = scr * k), colour = INK, size = 2) +
  annotate("text", x = 1.15, y = md$risk[1] + .10, label = "risk factors",
           family = "serif", size = 2.6, colour = ACC, hjust = 0) +
  annotate("text", x = 4.1, y = md$scr[4] * k + .10, label = "ever screened",
           family = "serif", size = 2.6, colour = INK, hjust = 0) +
  scale_x_continuous(breaks = 1:5,
                     labels = c("poorest", "2", "3", "4", "richest")) +
  scale_y_continuous(name = "Mean cervical cancer risk factors (0-4)",
                     sec.axis = sec_axis(~ . / k, name = "Ever screened (%)",
                                         labels = label_percent(scale = 1))) +
  labs(title = "D  Risk and screening across the wealth distribution",
       subtitle = "Cameroon, women aged 30-49", x = "Household wealth quintile") +
  th + theme(axis.title.y.left  = element_text(colour = ACC, size = 7.5),
             axis.title.y.right = element_text(colour = INK, size = 7.5))

fig <- (A | B_) / (C_ | D_) + plot_annotation(theme = theme(plot.margin = margin(2,2,2,2)))

dir.create(file.path(B, "figures"), showWarnings = FALSE)
ggsave(file.path(B, "figures/Figure1.pdf"), fig, width = 9.5, height = 7.4,
       device = cairo_pdf)
ggsave(file.path(B, "figures/Figure1.tiff"), fig, width = 9.5, height = 7.4,
       dpi = 600, compression = "lzw", device = "tiff")
cat("Figure 1 written.\n")
cat("Panel D: Cameroon risk vs screening by wealth quintile\n")
print(md)
cat("\nPanel C dose-response:\n")
print(data.frame(contacts = dr$ncontact, pct = round(100 * dr$screen, 2),
                 se = round(100 * dr$se, 2)), row.names = FALSE)

# PNG for embedding in the Word review copy. TIFF stays the submission master.
ggsave(file.path(B, "figures/Figure1.png"), fig, width = 9.5, height = 7.4,
       dpi = 300, bg = "white")
cat("Figure 1 PNG written for the Word copy.\n")
