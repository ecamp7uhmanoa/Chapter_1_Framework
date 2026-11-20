# ============================================================================
# 06_figure_3.R
# ----------------------------------------------------------------------------
# Figure 3. Prioritization scores for 15 candidate species across six
# criteria (each 1-3; maximum total 18). Higher scores = stronger case for
# new domestication investment. Descriptors in Table 1.
#
# Scores are entered by hand from the evidence tables:
#   C1 Research gap          Table S3 (relevant records: <=5 = 3, 6-20 = 2, >20 = 1)
#   C2 Climate vulnerability Table S3 / output/tables/c2_climate_scores.csv
#   C3 Food security         Table 1 descriptors
#   C4 Market readiness      Table 1 descriptors
#   C5 Deployment gap        Table S4 (named variety releases: 0 = 3, 1-5 = 2, >5 = 1)
#   C6 Program maturity      Table S4 (releases since 2016 or commercial seed system = 1)
# If any evidence table changes, update the scores here.
#
# Outputs: output/tables/priority_scores.csv
#          output/figures/Figure3_priority_scores.{png,pdf}
# ============================================================================

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)


# ---- 1. Scores --------------------------------------------------------------
scores_df <- tribble(
  ~common_name,        ~sci_name,                  ~region,        ~C1, ~C2, ~C3, ~C4, ~C5, ~C6,
  "Fonio",             "Digitaria exilis",         "Africa",         2,   2,   3,   3,   3,   2,
  "Spider plant",      "Gynandropsis gynandra",    "Africa",         1,   2,   2,   3,   2,   2,
  "Baobab",            "Adansonia digitata",       "Africa",         2,   2,   2,   3,   3,   2,
  "Enset",             "Ensete ventricosum",       "Africa",         1,   2,   3,   2,   1,   2,
  "Bambara groundnut", "Vigna subterranea",        "Africa",         1,   2,   3,   2,   2,   2,
  "Breadfruit",        "Artocarpus altilis",       "Asia/Pacific",   2,   2,   3,   3,   2,   2,
  "Tartary buckwheat", "Fagopyrum tataricum",      "Asia/Pacific",   1,   3,   2,   3,   1,   2,
  "Greater yam",       "Dioscorea alata",          "Asia/Pacific",   1,   2,   3,   3,   1,   1,
  "Rice bean",         "Vigna umbellata",          "Asia/Pacific",   1,   2,   2,   1,   1,   1,
  "Cañihua",      "Chenopodium pallidicaule", "Latin America",  3,   2,   2,   2,   1,   1,
  "Yacon",             "Smallanthus sonchifolius", "Latin America",  2,   2,   2,   2,   1,   2,
  "Tarwi",             "Lupinus mutabilis",        "Latin America",  2,   2,   2,   2,   1,   2,
  "Grain amaranth",    "Amaranthus cruentus",      "Latin America",  2,   2,   2,   3,   2,   2,
  "Silflower",         "Silphium integrifolium",   "North America",  2,   3,   1,   2,   3,   2,
  "Field pennycress",  "Thlaspi arvense",          "North America",  2,   3,   1,   2,   2,   1
) |>
  mutate(total = C1 + C2 + C3 + C4 + C5 + C6) |>
  arrange(desc(total), common_name)

write.csv(scores_df, here("output", "tables", "priority_scores.csv"),
          row.names = FALSE)
print(scores_df)


# ---- 2. Plot settings -------------------------------------------------------
score_colors  <- c("1" = "#5B9BD5", "2" = "white", "3" = "#ED7D31")
region_colors <- c("Africa" = "#F2C14E", "Asia/Pacific" = "#8B9556",
                   "Latin America" = "#4E9C8F", "North America" = "#5FBFD9")

criterion_labels <- c(
  C1 = "Research\ngap",
  C2 = "Climate\nvulnerability",
  C3 = "Food\nsecurity",
  C4 = "Market\nreadiness",
  C5 = "Deployment\ngap",
  C6 = "Program\nmaturity"
)

# Highest total at the top; ties in alphabetical order
species_levels <- rev(scores_df$common_name)

scores_long <- scores_df |>
  mutate(common_name = factor(common_name, levels = species_levels)) |>
  pivot_longer(C1:C6, names_to = "criterion", values_to = "score") |>
  mutate(criterion = factor(criterion, levels = names(criterion_labels),
                            labels = criterion_labels))

total_df <- scores_df |>
  mutate(common_name = factor(common_name, levels = species_levels))


# ---- 3. Panels --------------------------------------------------------------
p_heat <- ggplot(scores_long, aes(criterion, common_name, fill = factor(score))) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = score), size = 5.5, fontface = "bold", color = "grey20") +
  scale_fill_manual(values = score_colors, guide = "none") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(size = 14, face = "bold", lineheight = 1.2),
        axis.text.y = element_text(size = 12, face = "bold", hjust = 1),
        panel.grid  = element_blank(),
        plot.margin = margin(5, 0, 5, 5))

p_sci <- ggplot(total_df, aes(y = common_name, x = 0.5, label = sci_name)) +
  geom_text(fontface = "italic", size = 5.2, color = "grey40", hjust = 0) +
  scale_x_continuous(limits = c(0.5, 1), expand = c(0, 0)) +
  theme_void() +
  theme(plot.margin = margin(5, 0, 5, 5))

p_total <- ggplot(total_df, aes(total, common_name, fill = region)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = total), hjust = -0.2, size = 5.5,
            fontface = "bold", color = "grey20") +
  scale_fill_manual(values = region_colors, guide = "none") +
  scale_x_continuous(limits = c(0, 22), breaks = c(0, 6, 12, 18)) +
  labs(x = "Total score", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(axis.text.y        = element_blank(),
        axis.ticks.y       = element_blank(),
        axis.text.x        = element_text(size = 12),
        axis.title.x       = element_text(size = 12, face = "bold",
                                          margin = margin(t = 6)),
        panel.grid.minor   = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.margin        = margin(5, 15, 5, 5))


# ---- 4. Combine and save ----------------------------------------------------
figure3 <- p_heat + p_sci + p_total +
  plot_layout(widths = c(3, 1.1, 0.9)) +
  plot_annotation(theme = theme(plot.margin = margin(10, 10, 10, 10)))

ggsave(here("output", "figures", "Figure3_priority_scores.png"), figure3,
       width = 15, height = 8.5, dpi = 300, bg = "white")
ggsave(here("output", "figures", "Figure3_priority_scores.pdf"), figure3,
       width = 15, height = 8.5, device = cairo_pdf)

message("Figure 3 saved.")
