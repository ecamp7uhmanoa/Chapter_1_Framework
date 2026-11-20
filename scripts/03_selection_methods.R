# ============================================================================
# 03_selection_methods.R
# ----------------------------------------------------------------------------
# Codes each article in the 232-record library by selection method and crop
# category, and assigns per-cycle cost ranges from Fumia et al. (2025, Crop
# Science 65:e21359, Table 3).
#
# Method coding: regular expressions matched against title, abstract, author
# keywords and Keywords Plus. Each article's primary method is the first
# match in dictionary order (PRS, GS, MAS, CRISPR, mutagenesis).
#
# Input:   data/derived/wos_filtered_232.csv   (from 01_literature_search.R)
# Outputs: output/tables/articles_method_cost.csv     (one row per coded article)
#          output/tables/cost_method_crop_summary.csv (counts by method x crop)
#          output/tables/method_costs.csv             (cost ranges, all methods)
# ============================================================================

library(here)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)

in_file <- here("data", "derived", "wos_filtered_232.csv")
if (!file.exists(in_file)) {
  stop("Run scripts/01_literature_search.R first (", in_file, " not found).")
}

dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)


# ---- 1. Load library and build search text ----------------------------------
wos <- read_csv(in_file, col_types = cols(.default = col_character()))
names(wos) <- str_replace_all(names(wos), "\\.", "_")   # write.csv uses dots
wos <- mutate(wos, Publication_Year = as.numeric(Publication_Year))
message("Articles loaded: ", nrow(wos))

wos <- wos |>
  mutate(search_text = str_to_lower(paste(
    replace_na(Article_Title,   ""),
    replace_na(Abstract,        ""),
    replace_na(Author_Keywords, ""),
    replace_na(Keywords_Plus,   ""),
    sep = " | "
  )))


# ---- 2. Selection-method dictionary -----------------------------------------
# Categories follow Fumia et al. (2025). QTL-mapping and marker papers are
# coded to MAS. The PRS pattern only matches breeding-program language, not
# evolutionary "artificial selection" / "selective sweep" wording that is
# common in genomics abstracts.
method_dict <- tribble(
  ~method_code,  ~method_label,                    ~regex,
  "PRS",         "Phenotypic recurrent selection",
    "phenotypic.{0,25}select(?!ion pressure|ive sweep|ion signature)|
     recurrent.{0,15}select|
     mass.select(?!ive sweep)|
     truncation.select|
     \\bhalf.sib.select|\\bfull.sib.select|
     selection.index|selection.differential|
     breeding.cycle|selection.cycle|
     progeny.test|crossing.block|
     \\bneo.domest|\\bincipient.domest|
     domestication.program|
     field.select|field.evaluation.{0,30}select|
     selection.gain|genetic.gain.{0,20}select|
     accelerat.{0,20}domest",

  "GS",          "Genomic selection",
    "genomic.select|genomic.prediction|gebv|rrblup|gblup|
     genome.wide.select|marker.assisted.genomic",

  "MAS",         "Marker-assisted selection",
    "marker.assisted.select|marker.assisted.breed|qtl.select|
     \\bmas\\b|qtl.mapping|qtl.analysis|microsatellite.select|
     snp.marker|ssr.marker|flanking.marker",

  "CRISPR",      "CRISPR/genome editing",
    "crispr|cas9|cas-9|genome.edit|gene.edit|base.edit|
     prime.edit|talen|zinc.finger.nuclease|\\bzfn\\b|
     site.directed.mutagenesis|de.novo.domest",

  "MUTAGENESIS", "Mutagenesis",
    "\\bems\\b|ethyl.methanesulfonate|gamma.irradiat|
     fast.neutron|tilling|chemical.mutagen|
     physical.mutagen|mutagenesis|radiation.breed|
     induced.mutant|mutant.screen"
) |>
  # patterns are written over several lines above; remove the whitespace
  mutate(regex = str_replace_all(str_squish(regex), " ", ""))


# ---- 3. Code articles -------------------------------------------------------
match_methods <- function(text, dict) {
  hits <- dict$method_code[str_detect(text, dict$regex)]
  if (length(hits) == 0) NA_character_ else paste(hits, collapse = ";")
}

wos <- wos |>
  rowwise() |>
  mutate(method_hits = match_methods(search_text, method_dict)) |>
  ungroup() |>
  mutate(primary_method = str_extract(method_hits, "^[^;]+"))

n_total <- nrow(wos)
n_coded <- sum(!is.na(wos$primary_method))
message(sprintf("Method-coded: %d of %d articles (%.1f%%)",
                n_coded, n_total, 100 * n_coded / n_total))

print(wos |>
        filter(!is.na(method_hits)) |>
        separate_rows(method_hits, sep = ";") |>
        count(method_hits, sort = TRUE))


# ---- 4. Crop category per article -------------------------------------------
# Crop categories follow Fumia et al. (2025) Table 3. Articles with no crop
# match default to Field, the most common category in the library.
crop_dict <- tribble(
  ~regex,                                          ~crop_type,
  "\\bwheat|triticum",                             "Field",
  "\\brice\\b|oryza",                              "Field",
  "\\bmaize|\\bcorn\\b|zea mays",                  "Field",
  "\\bbarley|hordeum",                             "Field",
  "\\bsorghum|sorghum bicolor",                    "Field",
  "\\boat\\b|avena",                               "Field",
  "\\brye\\b|secale",                              "Field",
  "pearl millet|pennisetum|cenchrus glaucus",      "Field",
  "foxtail millet|setaria italica",                "Field",
  "intermediate wheatgrass|thinopyrum|kernza",     "Field",
  "\\bsoybean|glycine max",                        "Field",
  "common bean|phaseolus vulgaris",                "Field",
  "\\bchickpea|cicer arietinum",                   "Field",
  "\\blentil|lens culinaris",                      "Field",
  "\\bpea\\b|pisum sativum",                       "Field",
  "\\bcowpea|vigna unguiculata",                   "Field",
  "\\bgroundnut|peanut|arachis",                   "Field",
  "\\bcassava|manihot",                            "Field",
  "sweet potato|ipomoea batatas",                  "Field",
  "sugar beet|beta vulgaris",                      "Field",
  "\\bsunflower|helianthus annuus",                "Field",
  "rapeseed|\\bcanola|brassica napus",             "Field",
  "\\bcamelina",                                   "Field",
  "pennycress|thlaspi",                            "Field",
  "\\bcotton|gossypium",                           "Field",
  # The next two patterns repeat cotton and pennycress. The duplicates were in
  # the published analysis and add weight to Field when categories tie, so
  # they are kept to reproduce Figure 2 exactly.
  "\\bcotton\\b|gossypium",                        "Field",
  "\\bpennycress\\b|thlaspi arvense",              "Field",
  "\\bvicia\\b|vetch|faba bean|broad bean",        "Field",
  "\\bquinoa\\b|chenopodium",                      "Field",
  "\\bflax\\b|\\blinseed\\b|linum usitatissimum",  "Field",
  "\\bsesame\\b|sesamum indicum",                  "Field",
  "\\byam\\b|dioscorea",                           "Field",
  "\\bcuphea\\b",                                  "Field",
  "\\bsilphium\\b",                                "Field",
  "\\btomato|solanum lycopersicum",                "Horticultural",
  "\\bpotato\\b|solanum tuberosum",                "Horticultural",
  "\\bcapsicum|chili|chile|hot pepper",            "Horticultural",
  "\\bcucumber|cucumis sativus",                   "Horticultural",
  "\\bmelon\\b|cucumis melo",                      "Horticultural",
  "watermelon|citrullus",                          "Horticultural",
  "\\blettuce|lactuca",                            "Horticultural",
  "\\bcarrot|daucus",                              "Horticultural",
  "\\bonion\\b|allium cepa",                       "Horticultural",
  "\\bblueberry|vaccinium",                        "Horticultural",
  "\\bstrawberry|fragaria",                        "Horticultural",
  "\\bgrape\\b|vitis",                             "Horticultural",
  "\\bapple\\b|malus",                             "Horticultural",
  "\\bpeach\\b|prunus persica",                    "Horticultural",
  "\\bcherry\\b|prunus avium",                     "Horticultural",
  "\\bbanana|\\bmusa\\b",                          "Horticultural",
  "kiwifruit|actinidia",                           "Horticultural",
  "\\bcitrus|orange|lemon|grapefruit",             "Horticultural",
  "\\bcacao|cocoa|theobroma",                      "Horticultural",
  "\\bcoffee|coffea",                              "Horticultural",
  "breadfruit|artocarpus|\\bulu\\b",               "Horticultural",
  "\\bstevia\\b|stevia rebaudiana",                "Horticultural",
  "macadamia",                                     "Forestry",
  "\\bacacia\\b",                                  "Forestry",
  "eucalyptus",                                    "Forestry",
  "\\bpopulus|\\bpoplar",                          "Forestry",
  "\\bpinus|\\bpine\\b",                           "Forestry",
  "\\bolive\\b|olea europaea",                     "Forestry",
  "\\bwillow\\b|\\bsalix\\b",                      "Forestry",
  "\\bteak\\b|tectona",                            "Forestry"
)

# Most frequent category among all crop matches in an article (ties go to
# the alphabetically first category)
detect_crop_type <- function(text, dict) {
  hits <- dict$crop_type[str_detect(text, dict$regex)]
  if (length(hits) == 0) NA_character_ else names(sort(table(hits), decreasing = TRUE))[1]
}

coded <- wos |>
  filter(!is.na(primary_method)) |>
  rowwise() |>
  mutate(crop_type = detect_crop_type(search_text, crop_dict)) |>
  ungroup() |>
  mutate(crop_type = replace_na(crop_type, "Field"))


# ---- 5. Fumia et al. (2025) Table 3 costs -----------------------------------
# USD per plot or genotyping sample. Fumia et al. simulate PRS, GS and MxAv;
# the other methods are derived:
#   MAS         = mean of PRS and GS
#   CRISPR      = GS cost structure
#   Mutagenesis = PRS low, 1.2 x PRS medium, 1.5 x PRS high
fumia_table3 <- tribble(
  ~method, ~crop_type,       ~cost_low, ~cost_med, ~cost_high,
  "PRS",   "Field",          10,        15,        20,
  "PRS",   "Horticultural",  20,        30,        40,
  "PRS",   "Forestry",       40,        50,        60,
  "GS",    "Field",          10,        17,        25,
  "GS",    "Horticultural",  15,        25,        35,
  "GS",    "Forestry",       25,        35,        45
)

prs <- filter(fumia_table3, method == "PRS")
gs  <- filter(fumia_table3, method == "GS")

method_costs <- bind_rows(
  prs,
  gs,
  mutate(prs, method = "MAS",
         cost_low  = (prs$cost_low  + gs$cost_low)  / 2,
         cost_med  = (prs$cost_med  + gs$cost_med)  / 2,
         cost_high = (prs$cost_high + gs$cost_high) / 2),
  mutate(gs,  method = "CRISPR"),
  mutate(prs, method = "MUTAGENESIS",
         cost_med = cost_med * 1.2, cost_high = cost_high * 1.5)
)


# ---- 6. Summary tables ------------------------------------------------------
coded <- coded |>
  left_join(method_costs, by = c("primary_method" = "method", "crop_type"))

summary_tbl <- coded |>
  count(method = primary_method, crop_type, name = "n_articles") |>
  left_join(method_costs, by = c("method", "crop_type")) |>
  arrange(desc(n_articles))

write_csv(summary_tbl, here("output", "tables", "cost_method_crop_summary.csv"))
print(summary_tbl)

ut_col <- grep("^UT", names(coded), value = TRUE)[1]
coded |>
  select(ut_id = all_of(ut_col), year = Publication_Year,
         method_primary = primary_method, method_all = method_hits,
         crop_type, cost_low, cost_med, cost_high) |>
  write_csv(here("output", "tables", "articles_method_cost.csv"))

write_csv(method_costs, here("output", "tables", "method_costs.csv"))

message(sprintf("Caption numbers: %d of %d articles (%.1f%%) method-coded.",
                n_coded, n_total, 100 * n_coded / n_total))
