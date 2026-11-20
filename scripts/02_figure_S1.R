# ============================================================================
# 02_figure_S1.R
# ----------------------------------------------------------------------------
# Figure S1. Bibliometric overview of the 232-record library:
#   (A) publications per year, (B) top 20 WoS categories,
#   (C) top 30 author keywords, (D) word cloud of abstract terms.
#
# Input:   data/derived/wos_filtered_232.csv   (from 01_literature_search.R)
# Outputs: output/figures/FigureS1_bibliometric_overview.{png,pdf}
#          output/tables/abstract_word_frequencies.csv
# ============================================================================

library(here)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(patchwork)
library(wordcloud)
library(RColorBrewer)
library(tm)

in_file <- here("data", "derived", "wos_filtered_232.csv")
if (!file.exists(in_file)) {
  stop("Run scripts/01_literature_search.R first (", in_file, " not found).")
}
dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)

# Panel C: drop the umbrella keywords "domestication" and
# "domestication syndrome" and merge capitalisation variants, as described in
# the Figure S1 caption. Set to FALSE to reproduce the raw keyword counts.
clean_keywords <- TRUE

data_final <- read.csv(in_file, stringsAsFactors = FALSE)
message("Records loaded: ", nrow(data_final))


# ---- Figure S1 --------------------------------------------------------------
fig_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

# (A) Publications per year
year_counts <- data_final |> count(Publication.Year)

p_year <- ggplot(year_counts, aes(Publication.Year, n)) +
  geom_line(color = "#2E86AB", linewidth = 1.2) +
  geom_point(color = "#2E86AB", size = 3) +
  geom_smooth(method = "loess", formula = y ~ x, se = TRUE,
              color = "#A23B72", alpha = 0.2) +
  labs(x = "Publication year", y = "Number of publications") +
  fig_theme

# (B) Top 20 WoS categories
category_counts <- data_final |>
  count(WoS.Categories, sort = TRUE) |>
  slice_head(n = 20)

p_cat <- ggplot(category_counts, aes(reorder(WoS.Categories, n), n)) +
  geom_col(fill = "#2E86AB") +
  coord_flip() +
  labs(x = NULL, y = "Number of publications") +
  fig_theme +
  theme(axis.text.y = element_text(size = 8))

# (C) Top 30 author keywords
keywords <- data_final |>
  filter(!is.na(Author.Keywords), Author.Keywords != "") |>
  mutate(keyword = str_split(Author.Keywords, ";")) |>
  unnest(keyword) |>
  mutate(keyword = str_trim(keyword)) |>
  filter(keyword != "")

if (clean_keywords) {
  keywords <- keywords |>
    mutate(keyword = str_to_lower(keyword)) |>
    filter(!keyword %in% c("domestication", "domestication syndrome"))
}

keyword_freq <- keywords |> count(keyword, sort = TRUE) |> slice_head(n = 30)

p_kw <- ggplot(keyword_freq, aes(reorder(keyword, n), n)) +
  geom_col(fill = "#A23B72") +
  coord_flip() +
  labs(x = NULL, y = "Frequency") +
  fig_theme

# (D) Word cloud of abstract terms
abstracts <- data_final$Abstract[!is.na(data_final$Abstract) &
                                   data_final$Abstract != ""]

docs <- suppressWarnings(Corpus(VectorSource(abstracts)) |>
  tm_map(content_transformer(tolower)) |>
  tm_map(removeNumbers) |>
  tm_map(removePunctuation) |>
  tm_map(removeWords, stopwords("english")) |>
  tm_map(removeWords, c("also", "however", "can", "may", "within", "using",
                        "used", "will", "results", "study", "studies",
                        "analysis", "data", "based", "showed", "found")) |>
  tm_map(stripWhitespace))

word_freqs <- sort(rowSums(as.matrix(TermDocumentMatrix(docs))),
                   decreasing = TRUE)
write.csv(data.frame(word = names(word_freqs), freq = word_freqs),
          here("output", "tables", "abstract_word_frequencies.csv"),
          row.names = FALSE)

p_cloud <- wrap_elements(full = ~ {
  set.seed(1234)
  par(mar = c(0, 0, 0, 0))
  wordcloud(words = names(word_freqs), freq = word_freqs,
            min.freq = 10, max.words = 200, random.order = FALSE,
            rot.per = 0.35, colors = brewer.pal(8, "Dark2"),
            scale = c(4, 0.5))
})

figure_s1 <- (p_year | p_cat) / (p_kw | p_cloud) +
  plot_annotation(tag_levels = "A", tag_prefix = "(", tag_suffix = ")")

ggsave(here("output", "figures", "FigureS1_bibliometric_overview.png"),
       figure_s1, width = 16, height = 14, dpi = 300, bg = "white")
ggsave(here("output", "figures", "FigureS1_bibliometric_overview.pdf"),
       figure_s1, width = 16, height = 14)

message("Figure S1 saved.")
