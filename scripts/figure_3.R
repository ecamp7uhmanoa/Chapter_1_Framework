# ============================================================================
# 06_figure_3.R
# ----------------------------------------------------------------------------
# Figure 3. Investment gap profiles for 15 candidate species.
#   (a) Scores (1-3) for seven criteria grouped as urgency, pipeline gaps and
#       feasibility.
#   (b) Pipeline gap subtotal against feasibility subtotal.
# For urgency and pipeline gap criteria, 3 = greatest urgency or largest gap.
# For feasibility criteria, 3 = conditions most favorable to closing gaps.
# Descriptors in Table 1. Biology of the species sub-scores in Table S5.
#
# Scores are entered by hand from the evidence tables:
#   Research gap        Table S3 (relevant records: <=5 = 3, 6-20 = 2, >20 = 1)
#   Projected warming   Table S2/S3 (>2.5 C = 3, 1.5-2.5 C = 2, <1.5 C = 1)
#   Food security       Table 1 descriptors
#   Market readiness    Table 1 descriptors
#   Deployment gap      Table S4 (named releases: 0 = 3, 1-5 = 2, >5 = 1)
#   Program maturity    Table S4
#   Biology of species  Table S5 (rounded mean of three sub-scores)
# If any evidence table changes, update the scores here.
#
# Outputs: output/tables/gap_scores.csv
#          output/figures/Figure3_gap_profiles.{png,pdf}
# ============================================================================

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(ggrepel)

dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)


# ---- 1. Scores --------------------------------------------------------------
scores_df <- tribble(
  ~common_name,        ~sci_name,                  ~region,        ~research, ~warming, ~food, ~market, ~deployment, ~program, ~biology,
  "Fonio",             "Digitaria exilis",         "Africa",          2, 2, 3, 3, 3, 2, 2,
  "Spider plant",      "Gynandropsis gynandra",    "Africa",          1, 2, 2, 3, 2, 2, 3,
  "Baobab",            "Adansonia digitata",       "Africa",          2, 2, 2, 3, 3, 2, 2,
  "Enset",             "Ensete ventricosum",       "Africa",          1, 2, 3, 2, 1, 2, 2,
  "Bambara groundnut", "Vigna subterranea",        "Africa",          1, 2, 3, 2, 2, 2, 3,
  "Breadfruit",        "Artocarpus altilis",       "Asia/Pacific",    2, 2, 3, 3, 2, 2, 2,
  "Tartary buckwheat", "Fagopyrum tataricum",      "Asia/Pacific",    1, 3, 2, 3, 1, 2, 2,
  "Greater yam",       "Dioscorea alata",          "Asia/Pacific",    1, 2, 3, 3, 1, 1, 2,
  "Rice bean",         "Vigna umbellata",          "Asia/Pacific",    1, 2, 2, 1, 1, 1, 3,
  "Cañihua",           "Chenopodium pallidicaule", "Latin America",   3, 2, 2, 2, 1, 1, 2,
  "Yacon",             "Smallanthus sonchifolius", "Latin America",   2, 2, 2, 2, 1, 2, 1,
  "Tarwi",             "Lupinus mutabilis",        "Latin America",   2, 2, 2, 2, 1, 2, 3,
  "Grain amaranth",    "Amaranthus cruentus",      "Latin America",   2, 2, 2, 3, 2, 2, 3,
  "Silflower",         "Silphium integrifolium",   "North America",   2, 3, 1, 2, 3, 2, 2,
  "Field pennycress",  "Thlaspi arvense",          "North America",   2, 3, 1, 2, 2, 1, 3
) |>
  mutate(urgency     = warming + food,
         gaps        = research + deployment + program,
         feasibility = market + biology) |>
  arrange(desc(gaps), desc(feasibility), common_name)

write.csv(scores_df, here("output", "tables", "gap_scores.csv"), row.names = FALSE)
print(select(scores_df, common_name, urgency, gaps, feasibility))


# ---- 2. Plot settings -------------------------------------------------------
score_colors  <- c("1" = "#5B9BD5", "2" = "white", "3" = "#ED7D31")
region_colors <- c("Africa" = "#E0A800", "Asia/Pacific" = "#6B7A2E",
                   "Latin America" = "#2F8577", "North America" = "#3A9FC0")

criteria <- tibble(
  criterion = c("warming", "food",
                "research", "deployment", "program",
                "market", "biology"),
  label     = c("Projected\nwarming", "Food\nsecurity",
                "Research\ngap", "Deployment\ngap", "Program\nmaturity",
                "Market\nreadiness", "Biology of\nthe species"),
  group     = rep(c("Urgency", "Pipeline gaps", "Feasibility"), c(2, 3, 2))
)

species_levels <- rev(scores_df$common_name)

heat_df <- scores_df |>
  pivot_longer(c(warming, food, research, deployment, program, market, biology),
               names_to = "criterion", values_to = "score") |>
  left_join(criteria, by = "criterion") |>
  mutate(common_name = factor(common_name, levels = species_levels),
         x      = factor(paste(group, criterion), levels = paste(criteria$group, criteria$criterion)),
         group  = factor(group, levels = c("Urgency", "Pipeline gaps", "Feasibility")),
         fill   = as.character(score))

x_labels <- setNames(criteria$label, paste(criteria$group, criteria$criterion))


# ---- 3. Panel a: grouped heatmap --------------------------------------------
p_heat <- ggplot(heat_df, aes(x, common_name, fill = fill)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = score), size = 4.6, color = "grey15") +
  scale_fill_manual(values = score_colors, guide = "none") +
  scale_x_discrete(labels = x_labels, position = "top") +
  facet_grid(. ~ group, scales = "free_x", space = "free_x") +
  labs(x = NULL, y = NULL, title = "a") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x  = element_text(size = 14, face = "bold", lineheight = 1.1),
        axis.text.y  = element_text(size = 15, face = "bold"),
        strip.text   = element_text(size = 17, face = "bold"),
        strip.placement = "outside",
        panel.grid   = element_blank(),
        panel.spacing.x = unit(10, "pt"),
        plot.title   = element_text(face = "bold", size = 18))


# ---- 4. Panel b: gaps vs feasibility ----------------------------------------
# The plot is split into four equal quadrants. Dividing lines fall between
# integer subtotals (5.5 and 4.5) so that no species sits on a line:
# pipeline gaps >= 6 = larger gaps, feasibility >= 5 = more favorable.
gap_mid  <- 5.5
feas_mid <- 4.5
x_lim <- c(gap_mid - 3, gap_mid + 3)    # 2.5 to 8.5
y_lim <- c(feas_mid - 2, feas_mid + 2)  # 2.5 to 6.5

quad_df <- tibble(
  xmin  = c(gap_mid, x_lim[1], gap_mid, x_lim[1]),
  xmax  = c(x_lim[2], gap_mid, x_lim[2], gap_mid),
  ymin  = c(feas_mid, feas_mid, y_lim[1], y_lim[1]),
  ymax  = c(y_lim[2], y_lim[2], feas_mid, feas_mid),
  fill  = c("#E6F2EA", "#EAF0F7", "#F9EEE3", "#F2F2F2"),
  lx    = c(x_lim[2] - 0.08, x_lim[1] + 0.08, x_lim[2] - 0.08, x_lim[1] + 0.08),
  ly    = c(y_lim[2] - 0.08, y_lim[2] - 0.08, y_lim[1] + 0.08, y_lim[1] + 0.08),
  hjust = c(1, 0, 1, 0),
  vjust = c(1, 1, 0, 0),
  label = c("Invest in breeding", "Scale up and deploy",
            "Build foundations first", "Target specific barriers")
)

p_scatter <- ggplot(scores_df, aes(gaps, feasibility)) +
  geom_rect(data = quad_df,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = quad_df$fill, inherit.aes = FALSE) +
  geom_vline(xintercept = gap_mid,  color = "grey55", linewidth = 0.6) +
  geom_hline(yintercept = feas_mid, color = "grey55", linewidth = 0.6) +
  geom_text(data = quad_df,
            aes(lx, ly, label = label, hjust = hjust, vjust = vjust),
            inherit.aes = FALSE, size = 5, fontface = "bold", color = "grey25") +
  geom_point(aes(color = region), size = 4,
             position = position_jitter(width = 0.1, height = 0.1, seed = 7)) +
  geom_text_repel(aes(label = common_name, color = region), size = 4.6, fontface = "bold",
                  position = position_jitter(width = 0.1, height = 0.1, seed = 7),
                  box.padding = 0.45, min.segment.length = 0, seed = 7,
                  bg.color = "white", bg.r = 0.12,
                  show.legend = FALSE) +
  scale_color_manual(values = region_colors, name = NULL) +
  scale_x_continuous(limits = x_lim, breaks = 3:8, expand = c(0, 0)) +
  scale_y_continuous(limits = y_lim, breaks = 3:6, expand = c(0, 0)) +
  coord_fixed(ratio = 1.5) +
  labs(x = "Pipeline gaps  (smaller  \u2192  larger)",
       y = "Feasibility  (more difficult  \u2192  more favorable)", title = "b") +
  theme_minimal(base_size = 14) +
  theme(legend.position  = "bottom",
        legend.text      = element_text(size = 14),
        panel.grid       = element_blank(),
        axis.text        = element_text(size = 13),
        axis.title       = element_text(face = "bold", size = 14),
        plot.title       = element_text(face = "bold", size = 18))


# ---- 5. Combine and save ----------------------------------------------------
figure3 <- p_heat + p_scatter + plot_layout(widths = c(1.2, 1))

ggsave(here("output", "figures", "Figure3_gap_profiles.png"), figure3,
       width = 19, height = 8.5, dpi = 300, bg = "white")
ggsave(here("output", "figures", "Figure3_gap_profiles.pdf"), figure3,
       width = 19, height = 8.5, device = cairo_pdf)

message("Figure 3 saved.")
