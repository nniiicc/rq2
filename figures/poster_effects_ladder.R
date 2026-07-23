# Poster anchor figure (bare): effect-size ladder of average marginal effects.
# Reads notebooks/results/model1_marginal_effects.csv; writes svg/pdf/png.
library(ggplot2)

results_dir <- "/Users/nmweber/Desktop/rq2/notebooks/results"
out_dir <- "/Users/nmweber/Desktop/rq2/notebooks/figures"

ink <- "#0b0b0b"
ink2 <- "#52514e"
muted <- "#898781"
grid_col <- "#e1e0d9"
baseline <- "#c3c2b7"
blue <- "#2a78d6"
blue_dark <- "#184f95"

d <- read.csv(file.path(results_dir, "model1_marginal_effects.csv"))

labels <- c(
  "Incumbent vs challenger"   = "Incumbent  (vs challenger)",
  "Prohibition law vs no law" = "Prohibition law  (vs no AI law)",
  "Open seat vs challenger"   = "Open seat  (vs challenger)",
  "Republican vs Democrat"    = "Republican  (vs Democrat)",
  "Disclosure law vs no law"  = "Disclosure law  (vs no AI law)",
  "10x the funding"           = "Funding ×10"
)
plot_order <- names(labels)

d <- d[match(plot_order, d$contrast), ]
d$label <- factor(labels[d$contrast], levels = rev(unname(labels)))
d$sig <- d$significant %in% c("True", "TRUE", TRUE)
d$role <- ifelse(d$contrast == "Incumbent vs challenger", "headline",
                 ifelse(d$sig, "sig", "ns"))
d$value_lab <- paste0(
  sprintf("%+.1f pts", d$effect_pct_points),
  ifelse(d$sig, "", "  (n.s.)")
)
d$lab_x <- ifelse(d$effect_pct_points < 0, d$ci_low - 0.08, d$ci_high + 0.08)
d$lab_hjust <- ifelse(d$effect_pct_points < 0, 1, 0)

p <- ggplot(d, aes(x = effect_pct_points, y = label)) +
  geom_vline(xintercept = 0, color = baseline, linewidth = 0.7) +
  geom_linerange(
    aes(xmin = ci_low, xmax = ci_high, color = role, linewidth = role),
    lineend = "round"
  ) +
  geom_point(
    aes(color = role, fill = role, size = role),
    shape = 21, stroke = 1.4
  ) +
  scale_color_manual(
    values = c(headline = blue_dark, sig = blue, ns = muted), guide = "none"
  ) +
  scale_fill_manual(
    values = c(headline = blue_dark, sig = blue, ns = "white"), guide = "none"
  ) +
  scale_linewidth_manual(
    values = c(headline = 1.5, sig = 1.0, ns = 1.0), guide = "none"
  ) +
  scale_size_manual(
    values = c(headline = 4.6, sig = 3.4, ns = 3.4), guide = "none"
  ) +
  geom_text(
    aes(x = lab_x, label = value_lab, color = role, hjust = lab_hjust,
        fontface = ifelse(role == "headline", "bold", "plain")),
    size = 4.4, show.legend = FALSE
  ) +
  scale_x_continuous(limits = c(-2.75, 2.55), expand = expansion(mult = 0.02)) +
  labs(x = "Percentage points", y = NULL) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = grid_col, linewidth = 0.4),
    axis.text.y = element_text(color = ink, size = 13.5),
    axis.text.x = element_text(color = muted, size = 11.5),
    axis.title.x = element_text(color = ink2, size = 12.5, margin = margin(t = 10)),
    axis.line.x = element_line(color = baseline, linewidth = 0.5),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(10, 14, 10, 6)
  )

for (ext in c("svg", "pdf", "png")) {
  ggsave(
    file.path(out_dir, paste0("poster_effects_ladder_gg.", ext)),
    p, width = 9, height = 4.6, dpi = 300, bg = "white"
  )
}
cat("done\n")
