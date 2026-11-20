# ============================================================================
# 04_figure_2.R
# ----------------------------------------------------------------------------
# Figure 2. Cost of progress: (A) per-cycle cost ranges by selection method
# and crop category (Fumia et al. 2025, Table 3) with article counts;
# (B) method-coded articles per year.
#
# Inputs:  output/tables/method_costs.csv             (from 03_selection_methods.R)
#          output/tables/cost_method_crop_summary.csv
#          output/tables/articles_method_cost.csv
# Outputs: output/figures/Figure2_cost_of_progress.{png,pdf}
# ============================================================================

library(here)
library(dplyr)
library(readr)
library(ggplot2)
library(scales)
library(patchwork)

tbl_dir <- here("output", "tables")
if (!file.exists(file.path(tbl_dir, "articles_method_cost.csv"))) {
  stop("Run scripts/03_selection_methods.R first.")
}
dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)

method_costs <- read_csv(file.path(tbl_dir, "method_costs.csv"),
                         show_col_types = FALSE)
summary_tbl  <- read_csv(file.path(tbl_dir, "cost_method_crop_summary.csv"),
                         show_col_types = FALSE)
coded        <- read_csv(file.path(tbl_dir, "articles_method_cost.csv"),
                         show_col_types = FALSE) |>
  rename(Publication_Year = year, primary_method = method_primary)


# ---- Figure 2 ---------------------------------------------------------------
method_order <- c("PRS", "MAS", "GS", "MUTAGENESIS", "CRISPR")
method_names <- c(PRS = "PRS", MAS = "MAS", GS = "GS",
                  MUTAGENESIS = "Mutagenesis", CRISPR = "CRISPR")
crop_order   <- c("Field", "Horticultural", "Forestry")
crop_colours <- c(Field = "#4E9C81", Horticultural = "#E07B39",
                  Forestry = "#6B4C9A")
method_colours <- c(PRS = "#4E9C81", MAS = "#E07B39", GS = "#6B4C9A",
                    MUTAGENESIS = "#C8A217", CRISPR = "#C0392B")
y_max <- 75

# Explicit x positions: one slot per crop category within each method
add_x <- function(df) {
  df |>
    mutate(x = match(method, method_order) +
             (match(crop_type, crop_order) - 2) * 0.17,
           crop_type = factor(crop_type, levels = crop_order))
}

ranges <- add_x(method_costs)

count_labels <- summary_tbl |>
  filter(n_articles >= 3) |>
  add_x() |>
  mutate(y = pmin(cost_high + 5, y_max - 3),
         label = paste0("n=", n_articles))

# (A) Cost ranges by method and crop category
p_cost <- ggplot(ranges, aes(x = x, color = crop_type)) +
  geom_linerange(aes(ymin = cost_low, ymax = cost_high),
                 linewidth = 3, alpha = 0.22) +
  geom_point(aes(y = cost_med), size = 4) +
  geom_text(data = count_labels, aes(y = y, label = label),
            size = 4, fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = crop_colours, name = "Crop category") +
  scale_x_continuous(breaks = seq_along(method_order),
                     labels = method_names[method_order]) +
  scale_y_continuous(labels = dollar_format(prefix = "$"),
                     limits = c(0, y_max), breaks = seq(0, 70, 10),
                     oob = oob_keep) +   # keep bands that extend past the axis
  coord_cartesian(ylim = c(0, y_max)) +
  labs(x = "Selection method",
       y = "Cost per plot or sample (USD)\nBand: low-high; point: medium") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor   = element_blank(),
        axis.text.x        = element_text(size = 12, face = "bold"),
        legend.title       = element_text(size = 11, face = "bold"))

# (B) Method-coded articles per year
by_year <- coded |>
  count(Publication_Year, primary_method) |>
  mutate(primary_method = factor(primary_method, levels = method_order))

last_year <- max(by_year$Publication_Year)

p_year <- ggplot(by_year, aes(Publication_Year, n, fill = primary_method)) +
  geom_col(position = "stack", width = 0.75) +
  annotate("text", x = last_year, y = 0.5, label = "*",
           size = 6, color = "grey40", vjust = 0) +   # most recent year may be incomplete
  scale_fill_manual(values = method_colours, labels = method_names,
                    name = "Method", drop = FALSE) +
  scale_x_continuous(breaks = seq(2000, 2025, 5)) +
  scale_y_continuous(breaks = breaks_width(2)) +
  labs(x = "Publication year", y = "Articles (n)") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.title       = element_text(size = 11, face = "bold"))

figure2 <- p_cost / p_year +
  plot_annotation(tag_levels = "A")

ggsave(here("output", "figures", "Figure2_cost_of_progress.png"), figure2,
       width = 10, height = 9, dpi = 300, bg = "white")
ggsave(here("output", "figures", "Figure2_cost_of_progress.pdf"), figure2,
       width = 10, height = 9)

message("Figure 2 saved.")
