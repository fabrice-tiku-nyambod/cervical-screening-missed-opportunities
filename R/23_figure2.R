# Paper 2, Figure 2. Inequality measured two ways.
#   A  wealth-related inequality against national coverage
#   B  relative against absolute inequality, showing where relative measures
#      become unstable
#   C  absolute inequality on wealth against absolute inequality on risk
# Nothing here replaces Figure 1.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
  library(scales); library(ggrepel) })

B  <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
R  <- readRDS(file.path(B, "data/pooled/results.rds"))
si <- readRDS(file.path(B, "data/pooled/slope_index.rds"))

th <- theme_minimal(base_size = 9, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = .3, colour = "grey20"),
        axis.ticks = element_line(linewidth = .3, colour = "grey20"),
        plot.title = element_text(face = "bold", size = 10, hjust = 0),
        plot.subtitle = element_text(size = 7.6, colour = "grey30"),
        legend.position = "bottom")
INK <- "#1f3b57"; ACC <- "#b2432f"; GREY <- "grey60"

lab <- function(d) paste0(d$country,
        ifelse(d$country == "Kenya", paste0(" ", substr(d$year, 1, 4)), ""))

d <- R$ci |> mutate(nm = lab(R$ci)) |>
  left_join(R$cov |> mutate(nm = lab(R$cov)) |> select(nm, a3049), by = "nm") |>
  left_join(si |> mutate(nm = lab(si)) |> select(nm, SII_wealth, RII_wealth, SII_risk),
            by = "nm") |>
  filter(!is.na(C_wealth))

## ---- A. inequity against coverage --------------------------------------
ct <- cor.test(d$a3049, d$C_wealth, method = "spearman", exact = FALSE)
A <- ggplot(d, aes(a3049, C_wealth)) +
  geom_smooth(method = "lm", se = TRUE, colour = GREY, fill = "grey88",
              linewidth = .4, formula = y ~ x) +
  geom_point(colour = INK, size = 2) +
  geom_text_repel(aes(label = nm), family = "serif", size = 2.2,
                  colour = "grey25", min.segment.length = .2,
                  segment.size = .2, max.overlaps = 20) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(title = "A  Relative inequality against coverage",
       subtitle = sprintf("Spearman rho = %.2f, %s", ct$estimate,
                   ifelse(ct$p.value < .001, "p < 0.001",
                          sprintf("p = %.3f", ct$p.value))),
       x = "Ever screened, women aged 30-49",
       y = "Concentration index on wealth") + th

## ---- B. relative against absolute --------------------------------------
# RII is plotted on a log scale because it exceeds 1000 where coverage is near
# zero, which is the point of the panel.
B_ <- ggplot(d, aes(SII_wealth, RII_wealth)) +
  geom_hline(yintercept = 1, colour = "grey70", linewidth = .3) +
  geom_point(aes(size = a3049), colour = INK, alpha = .75) +
  geom_text_repel(aes(label = nm), family = "serif", size = 2.2,
                  colour = "grey25", min.segment.length = .2,
                  segment.size = .2, max.overlaps = 20) +
  scale_y_log10(labels = label_number(accuracy = 1)) +
  scale_size_continuous(range = c(1.2, 4.5), name = "coverage (%)") +
  labs(title = "B  Relative and absolute inequality diverge",
       subtitle = "relative inequality becomes unstable where coverage approaches zero",
       x = "Slope index of inequality, percentage points",
       y = "Relative index of inequality (log scale)") + th

## ---- C. absolute inequality, wealth against risk -----------------------
dc <- d |> filter(!is.na(SII_risk)) |> arrange(SII_wealth) |>
  mutate(nm = factor(nm, levels = nm))
dl <- dc |> select(nm, Wealth = SII_wealth, Risk = SII_risk) |>
  pivot_longer(-nm, names_to = "k", values_to = "v")
C_ <- ggplot(dl, aes(y = nm)) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = .4) +
  geom_segment(data = dc, aes(y = nm, yend = nm, x = SII_risk, xend = SII_wealth),
               colour = GREY, linewidth = .3, inherit.aes = FALSE) +
  geom_point(aes(x = v, colour = k, shape = k), size = 1.9) +
  scale_colour_manual(values = c(Wealth = INK, Risk = ACC), name = NULL) +
  scale_shape_manual(values = c(Wealth = 16, Risk = 17), name = NULL) +
  labs(title = "C  Absolute inequality, ranked two ways",
       subtitle = "slope index of inequality, percentage points, women aged 30-49",
       x = "Slope index of inequality (percentage points)", y = NULL) + th

fig <- (A | B_) / (C_ + plot_spacer() + plot_layout(widths = c(2, 1)))

ggsave(file.path(B, "figures/Figure2.tiff"), fig, width = 10, height = 8,
       dpi = 600, compression = "lzw", device = "tiff", bg = "white")
ggsave(file.path(B, "figures/Figure2.pdf"), fig, width = 10, height = 8,
       device = cairo_pdf)
ggsave(file.path(B, "figures/Figure2.png"), fig, width = 10, height = 8,
       dpi = 300, bg = "white")
cat("Figure 2 written: TIFF 600 dpi LZW, vector PDF, PNG.\n")
cat(sprintf("Panel A: Spearman rho = %.3f, p = %.4f\n", ct$estimate, ct$p.value))
cat("Panel B: RII range", round(min(d$RII_wealth, na.rm = TRUE), 1), "to",
    round(max(d$RII_wealth, na.rm = TRUE), 1), "\n")
