# ============================================================================
# 01_literature_search.R
# ----------------------------------------------------------------------------
# Builds the domestication literature library (n = 232) from the Web of
# Science export (Methods, "Bibliometric Search").
#
# Filtering steps:
#   1. Remove duplicate titles                      -> 528 records
#   2. Keep article-type documents                  -> 375
#   3. Keep biology-related WoS categories          -> 239
#   4. Keep publications from 2000 onward           -> 232
#
# Input:   data/raw/wos/Full_records_unfiltred_list_based_on_search_terms.csv
#          (WoS export; not redistributed, see data/raw/README.md)
# Outputs: data/derived/wos_filtered_232.csv     (full records; local only)
#          data/derived/wos_filtered_ut_ids.csv  (WoS accession numbers; shareable)
#          output/tables/wos_filtering_steps.csv
# ============================================================================

library(here)
library(dplyr)

wos_file <- here("data", "raw", "wos",
                 "Full_records_unfiltred_list_based_on_search_terms.csv")
if (!file.exists(wos_file)) {
  stop("WoS export not found at ", wos_file,
       "\nSee data/raw/README.md for how to obtain it.")
}

dir.create(here("data", "derived"),   recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)



# ---- 1. Load WoS export -----------------------------------------------------
raw_data <- read.csv(wos_file, stringsAsFactors = FALSE,
                     fileEncoding = "UTF-8-BOM")
message("Records loaded: ", nrow(raw_data))


# ---- 2. Filter --------------------------------------------------------------
# Step 1: duplicates (by title)
data_unique <- raw_data |>
  distinct(Article.Title, .keep_all = TRUE)

# Step 2: document type
article_types <- c("Article",
                   "Article; Data Paper",
                   "Article; Early Access",
                   "Letter",
                   "Article; Data Paper; Early Access")

data_articles <- data_unique |>
  filter(Document.Type %in% article_types)

# Step 3: WoS categories (biology-related; exact category strings as exported)
relevant_categories <- c(
  # Agricultural sciences
  "Agricultural Engineering; Agriculture, Multidisciplinary",
  "Agricultural Engineering; Agronomy",
  "Agriculture, Dairy & Animal Science; Agronomy; Plant Sciences",
  "Agriculture, Multidisciplinary",
  "Agriculture, Multidisciplinary; Agronomy",
  "Agriculture, Multidisciplinary; Agronomy; Biology",
  "Agriculture, Multidisciplinary; Agronomy; Forestry",
  "Agriculture, Multidisciplinary; Biology",
  "Agriculture, Multidisciplinary; Computer Science, Interdisciplinary Applications",
  "Agriculture, Multidisciplinary; Ecology",
  "Agriculture, Multidisciplinary; Ecology; Environmental Sciences",
  "Agriculture, Multidisciplinary; Environmental Sciences",
  "Agriculture, Multidisciplinary; Ethics; Environmental Sciences; History & Philosophy Of Science",
  "Agriculture, Multidisciplinary; Plant Sciences",
  # Agronomy
  "Agronomy",
  "Agronomy; Forestry",
  "Agronomy; Genetics & Heredity",
  "Agronomy; Horticulture",
  "Agronomy; Plant Sciences",
  "Agronomy; Plant Sciences; Chemistry, Analytical; Soil Science",
  "Agronomy; Plant Sciences; Genetics & Heredity; Horticulture",
  "Agronomy; Plant Sciences; Horticulture",
  "Agronomy; Plant Sciences; Soil Science",
  # Biochemistry and molecular biology
  "Biochemical Research Methods; Biochemistry & Molecular Biology",
  "Biochemical Research Methods; Biotechnology & Applied Microbiology; Computer Science, Interdisciplinary Applications; Mathematical & Computational Biology; Statistics & Probability",
  "Biochemical Research Methods; Mathematical & Computational Biology",
  "Biochemical Research Methods; Plant Sciences",
  "Biochemistry & Molecular Biology",
  "Biochemistry & Molecular Biology; Biotechnology & Applied Microbiology; Genetics & Heredity",
  "Biochemistry & Molecular Biology; Biotechnology & Applied Microbiology; Plant Sciences",
  "Biochemistry & Molecular Biology; Ecology",
  "Biochemistry & Molecular Biology; Ecology; Evolutionary Biology",
  "Biochemistry & Molecular Biology; Entomology",
  "Biochemistry & Molecular Biology; Evolutionary Biology; Genetics & Heredity",
  "Biochemistry & Molecular Biology; Genetics & Heredity",
  "Biochemistry & Molecular Biology; Plant Sciences",
  "Biochemistry & Molecular Biology; Plant Sciences; Cell Biology",
  # Biodiversity and conservation
  "Biodiversity Conservation",
  "Biodiversity Conservation; Ecology",
  "Biodiversity Conservation; Ecology; Environmental Sciences",
  "Biodiversity Conservation; Environmental Sciences",
  "Biodiversity Conservation; Genetics & Heredity",
  "Biodiversity Conservation; Plant Sciences; Ecology",
  # Biology
  "Biology",
  "Biology; Ecology; Evolutionary Biology",
  "Biology; Environmental Sciences",
  "Biology; Multidisciplinary Sciences",
  # Cell biology
  "Cell Biology",
  "Cell Biology; Genetics & Heredity",
  # Computer science
  "Computer Science, Artificial Intelligence",
  "Computer Science, Information Systems; Geography, Physical; Remote Sensing",
  # Ecology
  "Ecology",
  "Ecology; Engineering, Environmental; Environmental Sciences",
  "Ecology; Environmental Sciences",
  "Ecology; Environmental Studies",
  "Ecology; Evolutionary Biology",
  "Ecology; Evolutionary Biology; Genetics & Heredity",
  "Ecology; Forestry",
  "Ecology; Geography, Physical",
  # Environmental sciences
  "Environmental Sciences",
  # Evolutionary biology
  "Evolutionary Biology",
  "Evolutionary Biology; Genetics & Heredity",
  # Forestry
  "Forestry",
  "Forestry; Genetics & Heredity; Horticulture",
  "Forestry; Geography, Physical",
  # Genetics and heredity
  "Genetics & Heredity",
  "Genetics & Heredity; Mathematical & Computational Biology",
  "Genetics & Heredity; Microbiology",
  # Geography and geosciences
  "Geography",
  "Geography, Physical; Geosciences, Multidisciplinary",
  "Geography, Physical; Geosciences, Multidisciplinary; Paleontology",
  "Geography, Physical; Geosciences, Multidisciplinary; Remote Sensing; Imaging Science & Photographic Technology",
  # History
  "History; History & Philosophy Of Science",
  "History; History Of Social Sciences",
  # Horticulture
  "Horticulture",
  # Other
  "Infectious Diseases",
  "Integrative & Complementary Medicine",
  "Mathematical & Computational Biology",
  # Plant sciences
  "Plant Sciences",
  "Plant Sciences; Cell Biology",
  "Plant Sciences; Cell Biology; Developmental Biology",
  "Plant Sciences; Ecology",
  "Plant Sciences; Ecology; Forestry",
  "Plant Sciences; Environmental Sciences",
  "Plant Sciences; Environmental Sciences; Soil Science",
  "Plant Sciences; Evolutionary Biology",
  "Plant Sciences; Genetics & Heredity",
  "Plant Sciences; Genetics & Heredity; Horticulture",
  "Plant Sciences; Genetics & Heredity; Zoology",
  "Plant Sciences; Horticulture",
  "Plant Sciences; Microbiology",
  "Plant Sciences; Mycology",
  "Plant Sciences; Paleontology",
  "Plant Sciences; Reproductive Biology"
)

data_filtered <- data_articles |>
  filter(WoS.Categories %in% relevant_categories)

# Step 4: publication year
data_final <- data_filtered |>
  mutate(Publication.Year = as.numeric(as.character(Publication.Year))) |>
  filter(Publication.Year >= 2000)

filter_log <- data.frame(
  step      = c("Loaded", "Duplicate titles removed", "Article-type documents",
                "Biology-related WoS categories", "Published 2000 onward"),
  n_records = c(nrow(raw_data), nrow(data_unique), nrow(data_articles),
                nrow(data_filtered), nrow(data_final))
)
print(filter_log)
write.csv(filter_log, here("output", "tables", "wos_filtering_steps.csv"),
          row.names = FALSE)

message("Final library: ", nrow(data_final), " records, ",
        min(data_final$Publication.Year, na.rm = TRUE), "-",
        max(data_final$Publication.Year, na.rm = TRUE))


# ---- 3. Export --------------------------------------------------------------
# Full records stay local (WoS terms of use); accession numbers can be shared.
write.csv(data_final, here("data", "derived", "wos_filtered_232.csv"),
          row.names = FALSE)

ut_col <- grep("^UT", names(data_final), value = TRUE)[1]
write.csv(
  data.frame(ut_id = data_final[[ut_col]],
             publication_year = data_final$Publication.Year),
  here("data", "derived", "wos_filtered_ut_ids.csv"), row.names = FALSE
)

message("Library saved: data/derived/wos_filtered_232.csv")
