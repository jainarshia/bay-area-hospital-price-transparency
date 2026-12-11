library(tidyverse)

prices_df <- readRDS("data_clean/shiny_enriched_prices.rds")
iapds_df  <- readRDS("data_clean/shiny_iapds_metrics.rds")

# FIGURE 1: Self-Pay Cash Price Spread Across Bay Area Hospitals (Brain MRI 70551)
fig1_df <- prices_df %>%
  filter(cpt_code == "70551", payment_method == "Self-Pay / Cash (Uninsured)") %>%
  group_by(hospital_display, star_label) %>%
  summarise(cash_price = median(effective_price, na.rm = TRUE), .groups = "drop")

p1 <- ggplot(fig1_df, aes(x = reorder(hospital_display, cash_price), y = cash_price, fill = star_label)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = scales::dollar(cash_price, accuracy = 1)), hjust = -0.1, size = 3, fontface = "bold", color = "#14261C") +
  coord_flip(clip = "off") +
  scale_fill_manual(values = c(
    "5 / 5 Stars" = "#15803D",
    "4 / 5 Stars" = "#4ADE80",
    "3 / 5 Stars" = "#F472B6",
    "2 / 5 Stars" = "#BE185D"
  )) +
  scale_y_continuous(labels = scales::dollar_format(), expand = expansion(mult = c(0, 0.28))) +
  labs(
    title = "Figure 1: Brain MRI (CPT 70551) Self-Pay Cash Price Across 13 Hospitals",
    subtitle = "14.4x spread ($1,076 to $15,492) — 5-star UCSF offers the lowest cash rate",
    x = NULL,
    y = "Published Discounted Cash Price ($)",
    fill = "CMS Rating",
    caption = "Source: CMS v3.0 Machine-Readable Files & CMS Care Compare"
  ) +
  theme_minimal(base_size = 9.5) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 11, color = "#14532D"),
    plot.subtitle = element_text(size = 8.5, color = "#9D174D"),
    plot.margin = margin(t = 8, r = 34, b = 8, l = 10),
    panel.grid.major.y = element_blank(),
    legend.position = "right",
    legend.title = element_text(size = 8.5, face = "bold"),
    legend.text = element_text(size = 8)
  )

ggsave("board_figure_1_cash_spread.png", p1, width = 8, height = 4, dpi = 300, bg = "white")

# FIGURE 2: Price vs. CMS Star Rating Across Procedures (2x2 Grid for 8x4 Landscape)
fig2_df <- prices_df %>%
  filter(
    cpt_code %in% c("70551", "73721", "45378", "71046"),
    payment_method == "Self-Pay / Cash (Uninsured)",
    !is.na(cms_star_rating)
  ) %>%
  group_by(procedure_name, hospital_display, cms_star_rating) %>%
  summarise(cash_price = median(effective_price, na.rm = TRUE), .groups = "drop")

p2 <- ggplot(fig2_df, aes(x = cms_star_rating, y = cash_price)) +
  geom_jitter(width = 0.08, height = 0, size = 2.2, color = "#15803D", alpha = 0.85) +
  geom_smooth(method = "lm", se = FALSE, color = "#DB2777", linetype = "dashed", linewidth = 0.85) +
  facet_wrap(~procedure_name, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = 2:5, limits = c(1.7, 5.3)) +
  scale_y_continuous(labels = scales::dollar_format(), expand = expansion(mult = c(0.1, 0.16))) +
  labs(
    title = "Figure 2: Hospital Cash Price vs. CMS Care Compare Star Rating",
    subtitle = "Flat trendlines confirm near-zero correlation (p > 0.73): higher price ≠ higher quality",
    x = "CMS Overall Hospital Quality Star Rating (1–5 Stars)",
    y = "Self-Pay Cash Price ($)",
    caption = "Source: CMS v3.0 Machine-Readable Files & CMS Care Compare"
  ) +
  theme_bw(base_size = 9.5) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 11, color = "#14532D"),
    plot.subtitle = element_text(size = 8.5, color = "#9D174D"),
    plot.margin = margin(t = 8, r = 14, b = 8, l = 10),
    strip.background = element_rect(fill = "#15803D"),
    strip.text = element_text(color = "white", face = "bold", size = 8.5)
  )

ggsave("board_figure_2_price_vs_quality.png", p2, width = 8, height = 4, dpi = 300, bg = "white")

# FIGURE 3: IAPDS Disparity Ranking (Brain MRI 70551)
fig3_df <- iapds_df %>%
  filter(cpt_code == "70551")

p3 <- ggplot(fig3_df, aes(x = reorder(hospital_display, iapds_score), y = iapds_score, fill = iapds_score)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = paste0(iapds_score, " / 100")), hjust = -0.1, size = 3, fontface = "bold", color = "#14261C") +
  coord_flip(clip = "off") +
  scale_fill_gradient(low = "#16A34A", high = "#DB2777") +
  scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 126), expand = c(0, 0)) +
  labs(
    title = "Figure 3: Insurance-Adjusted Price Disparity Score (IAPDS) — Brain MRI",
    subtitle = "0 = Consistent & Fair Across Insurers (Green) | 100 = Extreme Dispersion (Pink)",
    x = NULL,
    y = "IAPDS Score (0–100)",
    caption = "Source: CMS v3.0 Machine-Readable Files & CMS Care Compare"
  ) +
  theme_minimal(base_size = 9.5) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 11, color = "#14532D"),
    plot.subtitle = element_text(size = 8.5, color = "#9D174D"),
    plot.margin = margin(t = 8, r = 36, b = 8, l = 10),
    panel.grid.major.y = element_blank(),
    legend.position = "none"
  )

ggsave("board_figure_3_iapds.png", p3, width = 8, height = 4, dpi = 300, bg = "white")
cat("Saved all 3 charts at width = 8, height = 4 inches (300 DPI)!\n")