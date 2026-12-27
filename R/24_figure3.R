# Paper 2, Figure 3. Cameroon in detail.
#   A  screening by what a woman knew about cervical cancer
#   B  screening by region
#   C  each risk factor across the wealth distribution
#   D  national coverage under conversion scenarios
# Nothing here replaces Figures 1 or 2.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
  library(survey); library(scales); library(haven) })
options(survey.lonely.psu = "adjust")

B  <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
cm <- zap_labels(readRDS(file.path(B, "data/cm2018_analysis.rds")))
cmf <- readRDS(file.path(B, "data/cm2018_analysis.rds"))   # labels kept for region

th <- theme_minimal(base_size = 9, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.line = element_line(linewidth = .3, colour = "grey20"),
        axis.ticks = element_line(linewidth = .3, colour = "grey20"),
        plot.title = element_text(face = "bold", size = 10, hjust = 0),
        plot.subtitle = element_text(size = 7.6, colour = "grey30"),
        legend.position = "bottom")
INK <- "#1f3b57"; ACC <- "#b2432f"

des <- svydesign(~v021, strata = ~v022, weights = ~w, data = cm, nest = TRUE)

## ---- A. screening by knowledge stratum ---------------------------------
cm2 <- cm |> mutate(know = case_when(
  heard == 0 ~ "Never heard of\ncervical cancer",
  heard == 1 & knows == 0 ~ "Heard of it,\nnot of a test",
  heard == 1 & knows == 1 ~ "Knew a test\nexists",
  TRUE ~ NA_character_)) |> filter(!is.na(know), !is.na(screen))
d2 <- svydesign(~v021, strata = ~v022, weights = ~w, data = cm2, nest = TRUE)
ka <- svyby(~screen, ~know, d2, svymean, na.rm = TRUE) |>
  mutate(lo = pmax(0, screen - 1.96*se), hi = screen + 1.96*se,
         know = factor(know, levels = c("Never heard of\ncervical cancer",
                                        "Heard of it,\nnot of a test",
                                        "Knew a test\nexists")))
A <- ggplot(ka, aes(know, 100*screen)) +
  geom_col(fill = INK, width = .6) +
  geom_errorbar(aes(ymin = 100*lo, ymax = 100*hi), width = .12, linewidth = .4) +
  geom_text(aes(label = sprintf("%.2f%%", 100*screen)), vjust = -0.9,
            family = "serif", size = 2.6) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, .18))) +
  labs(title = "A  Screening by what a woman knew",
       subtitle = "the screening question was asked of every respondent",
       x = NULL, y = NULL) + th

## ---- B. screening by region --------------------------------------------
cmr <- cm; cmr$regname <- as.character(as_factor(cmf$region))
dr <- svydesign(~v021, strata = ~v022, weights = ~w, data = cmr, nest = TRUE)
rb <- svyby(~screen, ~regname, dr, svymean, na.rm = TRUE) |> arrange(screen)
B_ <- ggplot(rb, aes(factor(regname, levels = regname), 100*screen)) +
  geom_col(fill = INK, width = .68) +
  geom_errorbar(aes(ymin = pmax(0, 100*(screen-1.96*se)),
                    ymax = 100*(screen+1.96*se)), width = .2, linewidth = .3) +
  coord_flip() +
  scale_y_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, .08))) +
  labs(title = "B  Screening by region",
       subtitle = "Cameroon, all women aged 15-49", x = NULL, y = NULL) + th

## ---- C. risk factors across the wealth distribution --------------------
d30 <- subset(des, age3049 == 1)
rf <- bind_rows(lapply(
  c(debut16 = "First sex before 16", part3 = "3+ lifetime partners",
    parity5 = "Parity 5+", hormon = "Hormonal contraception") |>
    (\(x) setNames(names(x), x))(),
  function(v) NULL))
vars <- c(debut16 = "First sex before 16", part3 = "3+ lifetime partners",
          parity5 = "Parity 5+", hormon = "Hormonal contraception")
rf <- bind_rows(lapply(names(vars), function(v) {
  r <- svyby(as.formula(paste0("~", v)), ~wealth, d30, svymean, na.rm = TRUE)
  data.frame(q = 1:5, pct = 100*r[[v]], f = vars[[v]])
}))
C_ <- ggplot(rf, aes(q, pct, colour = f)) +
  geom_line(linewidth = .55) + geom_point(size = 1.7) +
  scale_x_continuous(breaks = 1:5, labels = c("poorest","2","3","4","richest")) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  scale_colour_manual(values = c(INK, ACC, "#4f7a52", "#7a5c99"), name = NULL) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(title = "C  Risk factors across the wealth distribution",
       subtitle = "women aged 30-49", x = "Household wealth quintile", y = NULL) + th

## ---- D. conversion scenarios -------------------------------------------
pc   <- coef(svymean(~anycontact, des, na.rm = TRUE))
base <- coef(svymean(~screen, subset(des, anycontact == 0), na.rm = TRUE))
sc <- data.frame(conv = seq(0, 1, .01)) |>
  mutate(cov = 100 * (pc*conv + (1-pc)*base))
now <- coef(svymean(~screen, subset(des, anycontact == 1), na.rm = TRUE))
D_ <- ggplot(sc, aes(100*conv, cov)) +
  geom_hline(yintercept = 70, linetype = "22", colour = ACC, linewidth = .4) +
  geom_line(colour = INK, linewidth = .6) +
  annotate("point", x = 100*now, y = 100*(pc*now + (1-pc)*base),
           colour = ACC, size = 2.4) +
  annotate("text", x = 100*now + 3, y = 6, label = "current", family = "serif",
           size = 2.5, colour = ACC, hjust = 0) +
  annotate("text", x = 2, y = 72.5, label = "WHO target 70%", family = "serif",
           size = 2.5, colour = ACC, hjust = 0) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(0, 100)) +
  labs(title = "D  Coverage if existing contacts converted",
       subtitle = "Cameroon; contact coverage held at its observed 79.3%",
       x = "Share of health-system contacts resulting in screening",
       y = "National screening coverage") + th

fig <- (A | B_) / (C_ | D_)
ggsave(file.path(B, "figures/Figure3.tiff"), fig, width = 10, height = 8,
       dpi = 600, compression = "lzw", device = "tiff", bg = "white")
ggsave(file.path(B, "figures/Figure3.pdf"), fig, width = 10, height = 8,
       device = cairo_pdf)
ggsave(file.path(B, "figures/Figure3.png"), fig, width = 10, height = 8,
       dpi = 300, bg = "white")
cat("Figure 3 written: TIFF 600 dpi LZW, vector PDF, PNG.\n")
print(ka[, c("know","screen","se")], row.names = FALSE)
