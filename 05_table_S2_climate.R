# ============================================================================
# 05_table_S2_climate.R
# ----------------------------------------------------------------------------
# For the 15 candidate species:
#   - counts matches in the domestication library (Articles and Reviews,
#     2000-2025, before subject-category filtering; Results text)
#   - builds native-range polygons from GBIF records filtered to POWO
#     native-range countries
#   - extracts growing-season warming (four-model CMIP6 mean, four SSPs,
#     2041-2060 and 2081-2100) relative to the WorldClim 1970-2000 baseline
#   - assigns climate vulnerability (C2) scores from SSP2-4.5 2041-2060
#   - draws Table S2
#
# Growing seasons and native-range countries are listed, with sources, in
# Table S3.
#
# Inputs:  data/raw/wos/Full_records_unfiltred_list_based_on_search_terms.csv
#          WorldClim 2.1 and CMIP6 rasters (downloaded by geodata, cached in
#          data/cache/), GBIF occurrences (downloaded by rgbif)
# Outputs: output/tables/neo_candidate_article_counts.csv
#          output/tables/gbif_record_summary.csv
#          output/tables/neo_candidate_warming_growing_season.csv
#          output/tables/c2_climate_scores.csv
#          output/tables/tableS3_climate_inputs.csv
#          output/figures/TableS2_growing_season_warming.{png,pdf}
#          output/logs/05_table_S2_climate.log
#
# Reproducibility: GBIF occurrence data change over time, so a rerun on a
# later date can give slightly different polygons and warming values. The
# values reported in the paper are saved in
# results/neo_candidate_warming_growing_season.csv (GBIF accessed November
# 2026).
#
# Runtime: first run downloads ~2 GB of rasters (45-60 min); later runs reuse
# the cache. Start from a fresh R session.
# ============================================================================


# ---- 0. Paths and log -------------------------------------------------------
library(here)

wos_file  <- here("data", "raw", "wos",
                  "Full_records_unfiltred_list_based_on_search_terms.csv")
cache_dir <- here("data", "cache")
tab_dir   <- here("output", "tables")
fig_dir   <- here("output", "figures")
log_dir   <- here("output", "logs")
for (d in c(cache_dir, tab_dir, fig_dir, log_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
if (!file.exists(wos_file)) {
  stop("WoS export not found at ", wos_file,
       "\nSee data/raw/README.md for how to obtain it.")
}

run_date <- Sys.Date()
sink(file.path(log_dir, "05_table_S2_climate.log"), split = TRUE)
cat("Run date (GBIF access date):", format(run_date), "\n\n")


# ---- 1. Libraries -----------------------------------------------------------
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(ggplot2)
library(scales)
library(sf)
library(terra)
library(geodata)
library(rgbif)
library(patchwork)

cat("Libraries loaded.\n")


# ---- 2. Load and filter WoS corpus ------------------------------------------
# Deduplicated Articles and Reviews, 2000-2025, no subject-category filter.
# Used only to count candidate-species matches in the domestication library.
wos <- read_csv(
  wos_file,
  show_col_types = FALSE,
  locale         = locale(encoding = "UTF-8")
)

wos_filt <- wos |>
  dplyr::filter(`Document Type` %in% c(
    "Article", "Review", "Article; Early Access",
    "Review; Early Access", "Article; Book Chapter",
    "Review; Book Chapter"
  )) |>
  dplyr::filter(`Publication Year` >= 2000, `Publication Year` <= 2025) |>
  dplyr::distinct(`Article Title`, `Publication Year`, .keep_all = TRUE)

cat("Filtered WoS records:", nrow(wos_filt), "\n")

wos_filt <- wos_filt |>
  dplyr::mutate(
    search_text = paste(
      tidyr::replace_na(`Article Title`,   ""),
      tidyr::replace_na(Abstract,          ""),
      tidyr::replace_na(`Author Keywords`, ""),
      tidyr::replace_na(`Keywords Plus`,   ""),
      sep = " | "
    ) |> stringr::str_to_lower()
  )


# ---- 3. Species dictionary, search patterns, native ranges ------------------
neo_dict <- tibble::tribble(
  ~common_name,        ~genus,         ~species,         ~region,        ~grow_months,

  # Growing season months: integer vectors of month numbers.
  # Seasons spanning year-end list all months. Sources in Table S3.

  "fonio",             "Digitaria",    "exilis",         "Africa",        list(5:11),             # May-Nov; Burton et al. 2024
  "bambara groundnut", "Vigna",        "subterranea",    "Africa",        list(3:12),             # Mar-Dec; Kouassi & Zoro Bi 2010
  "enset",             "Ensete",       "ventricosum",    "Africa",        list(1:12),             # year-round; Bora & Haile 2024
  "spider plant",      "Gynandropsis", "gynandra",       "Africa",        list(5:10),             # May-Oct; Ventosa-Febles (CABI)
  "baobab",            "Adansonia",    "digitata",       "Africa",        list(c(7:12, 1:3)),     # Jul-Mar; Assogbadjo et al. 2021
  "tartary buckwheat", "Fagopyrum",    "tataricum",      "Asia/Pacific",  list(3:11),             # Mar-Nov; Dai et al. 2025
  "greater yam",       "Dioscorea",    "alata",          "Asia/Pacific",  list(1:12),             # year-round; Sunitha et al. 2020
  "rice bean",         "Vigna",        "umbellata",      "Asia/Pacific",  list(6:11),             # Jun-Nov; Rajerison 2006
  "breadfruit",        "Artocarpus",   "altilis",        "Asia/Pacific",  list(6:11),             # Jun-Nov; Fownes & Raynor 1991
  "canihua",           "Chenopodium",  "pallidicaule",   "Latin America", list(c(9:12, 1:4)),     # Sep-Apr; Rodr\u00edguez et al. 2017
  "tarwi",             "Lupinus",      "mutabilis",      "Latin America", list(c(11:12, 1:9)),    # Nov-Sep; Swisscontact et al. 2020
  "grain amaranth",    "Amaranthus",   "cruentus",       "Latin America", list(5:11),             # May-Nov; Sanchez-Marroquin et al. 1985
  "yacon",             "Smallanthus",  "sonchifolius",   "Latin America", list(1:12),             # year-round; Seminario et al. 2003
  "silflower",         "Silphium",     "integrifolium",  "North America", list(5:10),             # May-Oct; Vilela et al. 2018; Schiffner et al. 2020
  "field pennycress",  "Thlaspi",      "arvense",        "North America", list(c(9:12, 1:7))      # Sep-Jul; Cubins et al. 2019
) |>
  dplyr::mutate(species_name = paste(genus, species))

# Name patterns: scientific names, taxonomic synonyms, spelling/accent
# variants, and established common names. Ambiguous terms (e.g., "ulu",
# "stinkweed", bare genus names) are excluded to avoid false matches.
neo_regex <- c(
  "fonio"             = "\\bfonio\\b|digitaria exilis|\\bacha\\b",
  "bambara groundnut" = "bambara groundnut|bambara bean|vigna subterranea|voandzeia subterranea",
  "enset"             = "\\benset\\b|ensete ventricosum|musa ensete|abyssinian banana|false banana",
  "spider plant"      = "spider plant|gynandropsis gynandra|cleome gynandra|african cabbage",
  "baobab"            = "\\bbaobab\\b|adansonia digitata|monkey[- ]bread",
  "tartary buckwheat" = "tartary buckwheat|bitter buckwheat|fagopyrum tataricum|fagopyrum tartaricum",
  "greater yam"       = "greater yam|purple yam|water yam|winged yam|dioscorea alata",
  "rice bean"         = "rice ?bean|vigna umbellata|phaseolus calcaratus",
  "breadfruit"        = "breadfruit|artocarpus altilis|artocarpus communis",
  "canihua"           = "\\bca[n\u00f1]ihua\\b|\\bka[n\u00f1]iwa\\b|\\bca[n\u00f1]ahua\\b|chenopodium pallidicaule",
  "tarwi"             = "\\btarwi\\b|\\bchocho\\b|andean lupin|pearl lupin|lupinus mutabilis",
  "grain amaranth"    = "grain amaranth|amaranthus cruentus",
  "yacon"             = "\\byac[o\u00f3]n\\b|smallanthus sonchifolius|polymnia sonchifolia",
  "silflower"         = "silflower|whole-?leaf rosinweed|silphium integrifolium",
  "field pennycress"  = "pennycress|thlaspi arvense"
)

# Native-range countries from POWO "Native to" distributions (checked
# October 2026), translated from WGSRPD botanical regions to ISO 3166-1
# alpha-2 codes. Countries POWO lists only as "Introduced into" are excluded.
# Translation: Lesser Sunda Is. -> ID, TL; Borneo -> BN, ID, MY;
# New Guinea -> PG, ID; East Himalaya -> BT, IN; West Himalaya -> IN, PK;
# South African provinces -> ZA; Caprivi Strip -> NA; Sudan-South Sudan ->
# SD, SS; Gulf of Guinea Is. -> ST; Gulf States -> AE, QA, BH;
# Transcaucasus -> AM, AZ, GE; NW. Balkan Pen. -> SI, HR, BA, RS, ME, MK;
# Baltic States -> EE, LV, LT; Russian and Chinese regions -> RU, CN;
# Palestine (WGSRPD) -> IL, PS, JO; Krym -> UA; Ukraine (WGSRPD) -> UA, MD.
# Limitation: GBIF filtering is by country, so partly native countries are
# kept whole (e.g., all of China for Tartary buckwheat).
native_countries <- list(
  # Africa
  "Digitaria exilis"         = c("BJ","BF","CM","GM","GH","GN","CI","ML","NE","NG","SN","SL","TG"),
  "Vigna subterranea"        = c("CM","CF","TD","NG","SD","SS"),
  "Ensete ventricosum"       = c("AO","BI","CD","ET","KE","MW","MZ","RW","SD","SS",
                                 "TZ","UG","ZM","ZW","ZA"),
  "Gynandropsis gynandra"    = c("AO","BJ","BW","BF","BI","CM","CV","CF","TD","CG","DJ","CD",
                                 "EG","ER","ET","GA","GH","GN","GW","ST","CI","KE","LY","MG",
                                 "MW","ML","MR","MZ","NA","NE","NG","RW","SN","SL","SO","SD",
                                 "SS","TZ","TG","UG","ZM","ZW","ZA",
                                 "AE","QA","BH","OM","SA","YE","PS",
                                 "IN","BD","BT","NP","PK","LK","MV",
                                 "CN","KH","LA","MM","TH","VN","MY","BN","ID","TL","PH","PG",
                                 "CX","CC","AU"),
  "Adansonia digitata"       = c("AO","BJ","BW","BF","CM","CF","TD","CG","CD","ER","ET","GM",
                                 "GH","GN","GW","ST","CI","KE","MW","ML","MR","MZ","NA","NE",
                                 "NG","ZA","OM","SN","SL","SO","SD","SS","TZ","TG","UG","YE",
                                 "ZM","ZW"),
  # Asia / Pacific
  "Fagopyrum tataricum"      = c("CN"),
  "Dioscorea alata"          = c("IN","BD","BT","NP","MM","TH","KH","VN","MY","BN","ID","TL",
                                 "PH","PG","CX"),
  "Vigna umbellata"          = c("IN","BD","BT","PK","LK","CN","TW","JP","MM","TH","LA","VN",
                                 "MY","ID","TL","PH","PG","SB"),
  "Artocarpus altilis"       = c("FM","PW","GU","MP"),
  # Latin America
  "Chenopodium pallidicaule" = c("PE","BO","AR"),
  "Lupinus mutabilis"        = c("PE","BO","EC","CO","VE"),
  "Amaranthus cruentus"      = c("MX","GT","SV","HN","NI"),
  "Smallanthus sonchifolius" = c("PE","BO","EC","CO"),
  # North America
  "Silphium integrifolium"   = c("US","CA"),
  "Thlaspi arvense"          = c("AF","AL","AT","BY","BE","BG","BA","HR","CZ","SK","DK","EE",
                                 "LV","LT","FI","FR","DE","GR","HU","IT","NL","NO","PL","PT",
                                 "RO","RS","ME","MK","SI","ES","SE","CH","UA","MD","RU","TR",
                                 "AM","AZ","GE","IR","IL","PS","JO","KZ","KG","TJ","TM","UZ",
                                 "PK","IN","NP","BT","CN","MN","JP")
)

# Safety check: every species has a country list
missing_lists <- setdiff(neo_dict$species_name, names(native_countries))
if (length(missing_lists) > 0) {
  stop("No native country list for: ", paste(missing_lists, collapse = ", "))
}

cat("Species dictionary built:", nrow(neo_dict), "species.\n")


# ---- 4. Count WoS articles per species --------------------------------------
count_articles <- function(text, regex_vec) {
  hits <- names(regex_vec)[stringr::str_detect(text, regex_vec)]
  if (length(hits) == 0) return(NA_character_)
  paste(hits, collapse = ";")
}

wos_hits <- wos_filt |>
  dplyr::rowwise() |>
  dplyr::mutate(neo_hits = count_articles(search_text, neo_regex)) |>
  dplyr::ungroup()

neo_counts <- wos_hits |>
  dplyr::filter(!is.na(neo_hits)) |>
  tidyr::separate_rows(neo_hits, sep = ";") |>
  dplyr::count(neo_hits, name = "n_articles") |>
  dplyr::rename(common_name = neo_hits)

neo_counts_full <- neo_dict |>
  dplyr::select(common_name, genus, species, region, species_name) |>
  dplyr::left_join(neo_counts, by = "common_name") |>
  dplyr::mutate(n_articles = tidyr::replace_na(n_articles, 0L)) |>
  dplyr::arrange(region, common_name)

cat("\nWoS article counts:\n")
print(neo_counts_full |> dplyr::select(common_name, region, n_articles))
readr::write_csv(neo_counts_full, file.path(tab_dir, "neo_candidate_article_counts.csv"))


# ---- 5. Download monthly temperature rasters (4 models) --------------------
cat("\nDownloading monthly temperature rasters...\n")
cat("Four models x 4 SSPs x 2 timepoints = 32 pairs. Allow 45-60 minutes.\n")

models <- c("ACCESS-CM2", "BCC-CSM2-MR", "IPSL-CM6A-LR", "MIROC6")
ssps   <- c("126", "245", "370", "585")
times  <- c("2041-2060", "2081-2100")

# Baseline: WorldClim 2.1 monthly mean temperature, 1970-2000 (12 layers)
cat("  Downloading WorldClim baseline monthly tavg...\n")
tavg_baseline <- geodata::worldclim_global(
  var  = "tavg",
  res  = 10,
  path = cache_dir
)
cat("  Baseline layers:", terra::nlyr(tavg_baseline), "\n")

# Future: tavg = (tmax + tmin) / 2 per model/ssp/time, 12 monthly layers
tavg_future <- list()

for (model in models) {
  cat("\n  Model:", model, "\n")
  tavg_future[[model]] <- list()

  for (ssp in ssps) {
    tavg_future[[model]][[ssp]] <- list()

    for (time in times) {
      cat("    SSP", ssp, time, "... ")

      tmax <- tryCatch(
        geodata::cmip6_world(
          model = model, ssp = ssp, time = time,
          var = "tmax", res = 10, path = cache_dir
        ),
        error = function(e) { cat("tmax FAILED "); NULL }
      )

      tmin <- tryCatch(
        geodata::cmip6_world(
          model = model, ssp = ssp, time = time,
          var = "tmin", res = 10, path = cache_dir
        ),
        error = function(e) { cat("tmin FAILED "); NULL }
      )

      if (is.null(tmax) || is.null(tmin)) {
        cat("skipped\n")
        tavg_future[[model]][[ssp]][[time]] <- NULL
        next
      }

      tmax_r <- terra::resample(tmax, tavg_baseline, method = "bilinear")
      tmin_r <- terra::resample(tmin, tavg_baseline, method = "bilinear")
      tavg_future[[model]][[ssp]][[time]] <- (tmax_r + tmin_r) / 2

      rm(tmax, tmin, tmax_r, tmin_r)
      gc()
      cat("done\n")
    }
  }
  gc()
  cat("  Model", model, "complete.\n")
}

cat("\nAll rasters downloaded.\n")


# ---- 6. Pull GBIF occurrence data (POWO native range filtered) --------------
cat("\nFetching GBIF occurrence data...\n")

get_range_polygon <- function(sp_name) {
  cat(" ", sp_name, "... ")

  native_iso <- native_countries[[sp_name]]

  bb <- tryCatch(
    rgbif::name_backbone(name = sp_name),
    error = function(e) NULL
  )
  if (is.null(bb) || is.null(bb$usageKey) || is.na(bb$usageKey)) {
    cat("no GBIF key\n"); return(NULL)
  }

  # Use the accepted name's key if the searched name is a GBIF synonym,
  # so records filed under the accepted name are included.
  accepted_key <- if ("acceptedUsageKey" %in% names(bb)) bb$acceptedUsageKey else NA
  occ_key <- if (!is.null(accepted_key) && !is.na(accepted_key)) accepted_key else bb$usageKey
  gbif_status <- if ("status" %in% names(bb)) bb$status else NA_character_
  cat("[GBIF status:", gbif_status, "| key:", occ_key, "] ")

  occ_raw <- tryCatch(
    rgbif::occ_search(
      taxonKey      = occ_key,
      hasCoordinate = TRUE,
      limit         = 5000,
      fields        = c("decimalLatitude", "decimalLongitude",
                        "countryCode", "establishmentMeans")
    )$data,
    error = function(e) NULL
  )
  if (is.null(occ_raw) || nrow(occ_raw) == 0) {
    cat("no records\n"); return(NULL)
  }

  if (!"establishmentMeans" %in% names(occ_raw)) occ_raw$establishmentMeans <- NA_character_
  if (!"countryCode"        %in% names(occ_raw)) occ_raw$countryCode        <- NA_character_

  all_coords <- occ_raw[
    !is.na(occ_raw$decimalLatitude)  &
    !is.na(occ_raw$decimalLongitude) &
    abs(occ_raw$decimalLatitude)  <= 90 &
    abs(occ_raw$decimalLongitude) <= 180, ]

  # Step 1: keep records flagged native (or unflagged), in POWO native countries
  em_upper      <- toupper(all_coords$establishmentMeans)
  native_coords <- all_coords[is.na(em_upper) | em_upper == "NATIVE", ]
  native_coords <- native_coords[
    !is.na(native_coords$countryCode) &
    native_coords$countryCode %in% native_iso, ]

  # Step 2: if fewer than 10 remain, relax establishmentMeans, keep country filter
  used_fallback <- FALSE
  if (nrow(native_coords) < 10) {
    cat("[country-only fallback] ")
    used_fallback <- TRUE
    native_coords <- all_coords[
      !is.na(all_coords$countryCode) &
      all_coords$countryCode %in% native_iso, ]
  }

  if (nrow(native_coords) < 10) {
    cat("insufficient records (n =", nrow(native_coords), ")\n")
    return(list(species = sp_name, polygon = NULL,
                n_points = nrow(native_coords), fallback = used_fallback,
                gbif_status = gbif_status,
                n_countries = length(unique(native_coords$countryCode))))
  }

  pts  <- sf::st_as_sf(
    data.frame(lon = native_coords$decimalLongitude,
               lat = native_coords$decimalLatitude),
    coords = c("lon", "lat"), crs = 4326
  )
  hull <- sf::st_convex_hull(sf::st_union(pts))

  cat("n =", nrow(native_coords), "\n")
  list(species = sp_name, polygon = hull, n_points = nrow(native_coords),
       fallback = used_fallback, gbif_status = gbif_status,
       n_countries = length(unique(native_coords$countryCode)))
}

range_list <- lapply(neo_dict$species_name, get_range_polygon)
names(range_list) <- neo_dict$species_name

# Record summary per species (for checking and the Methods)
gbif_summary <- tibble::tibble(
  species_name = neo_dict$species_name,
  gbif_status  = vapply(range_list, function(x) if (is.null(x)) NA_character_ else as.character(x$gbif_status), character(1)),
  n_records    = vapply(range_list, function(x) if (is.null(x)) NA_integer_ else as.integer(x$n_points), integer(1)),
  n_countries_with_records = vapply(range_list, function(x) if (is.null(x)) NA_integer_ else as.integer(x$n_countries), integer(1)),
  country_only_fallback = vapply(range_list, function(x) if (is.null(x)) NA else x$fallback, logical(1)),
  polygon_built = vapply(range_list, function(x) !is.null(x) && !is.null(x$polygon), logical(1))
)
cat("\nGBIF record summary:\n")
print(gbif_summary, n = Inf)
readr::write_csv(gbif_summary, file.path(tab_dir, "gbif_record_summary.csv"))

if (any(!gbif_summary$polygon_built)) {
  cat("\nWARNING: no range polygon for:",
      paste(gbif_summary$species_name[!gbif_summary$polygon_built], collapse = ", "),
      "\nThese species will have NA warming. Decide how to handle before updating tables.\n")
}


# ---- 7. Extract growing-season temperature change per species ---------------
cat("\nExtracting growing-season warming per species...\n")

extract_season_mean <- function(raster_12, months) {
  if (is.null(raster_12)) return(NULL)
  terra::mean(raster_12[[months]])
}

extract_poly_mean <- function(seasonal_delta, polygon) {
  if (is.null(seasonal_delta) || is.null(polygon)) return(NA_real_)
  tryCatch({
    pv  <- terra::vect(polygon)
    cr  <- terra::crop(seasonal_delta, pv)
    msk <- terra::mask(cr, pv)
    as.numeric(terra::global(msk, "mean", na.rm = TRUE))
  }, error = function(e) NA_real_)
}

warming_results <- neo_dict |>
  dplyr::select(common_name, genus, species, region, species_name, grow_months)

scenario_combos <- expand.grid(
  ssp  = ssps,
  time = times,
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(col_name = paste0("ssp", ssp, "_", gsub("-", "_", time)))

for (i in seq_len(nrow(scenario_combos))) {
  ssp      <- scenario_combos$ssp[i]
  time     <- scenario_combos$time[i]
  col_name <- scenario_combos$col_name[i]

  cat("\n  Extracting SSP", ssp, time, "...\n")

  col_vals <- vapply(seq_len(nrow(neo_dict)), function(j) {
    sp_name <- neo_dict$species_name[j]
    months  <- neo_dict$grow_months[[j]]
    rp      <- range_list[[sp_name]]
    if (is.null(rp) || is.null(rp$polygon)) return(NA_real_)

    baseline_season <- extract_season_mean(tavg_baseline, months)

    model_deltas <- vapply(models, function(m) {
      fut <- tavg_future[[m]][[ssp]][[time]]
      if (is.null(fut)) return(NA_real_)
      fut_season <- extract_season_mean(fut, months)
      delta      <- fut_season - baseline_season
      extract_poly_mean(delta, rp$polygon)
    }, numeric(1))

    if (all(is.na(model_deltas))) return(NA_real_)
    val <- mean(model_deltas, na.rm = TRUE)
    cat("   ", sp_name, ":", round(val, 2), "degC\n")
    val
  }, numeric(1))

  warming_results[[col_name]] <- round(col_vals, 2)
}

warming_results <- warming_results |> dplyr::select(-grow_months)

cat("\nGrowing-season warming extraction complete.\n")
print(warming_results |>
  dplyr::select(common_name, region, dplyr::starts_with("ssp")))

readr::write_csv(warming_results, file.path(tab_dir, "neo_candidate_warming_growing_season.csv"))


# ---- 8. C2 climate scores and Table S3 climate inputs ----------------------
# C2 from SSP2-4.5 2041-2060 growing-season warming relative to 1970-2000.
# Lower cutoff set at the Paris Agreement 1.5 degC target:
# > 2.5 degC = 3, 1.5-2.5 degC = 2, < 1.5 degC = 1
score_c2 <- function(x) {
  dplyr::case_when(
    is.na(x)  ~ NA_integer_,
    x > 2.5   ~ 3L,
    x >= 1.5  ~ 2L,
    TRUE      ~ 1L
  )
}

c2_scores <- warming_results |>
  dplyr::select(common_name, region, species_name, ssp245_2041_2060) |>
  dplyr::mutate(C2_new = score_c2(ssp245_2041_2060)) |>
  dplyr::arrange(dplyr::desc(ssp245_2041_2060))

cat("\nC2 climate scores (used in scripts/06_figure_3.R):\n")
print(c2_scores, n = Inf)
readr::write_csv(c2_scores, file.path(tab_dir, "c2_climate_scores.csv"))

table_s3_inputs <- neo_dict |>
  dplyr::select(common_name, species_name, region) |>
  dplyr::mutate(
    native_range_countries_POWO = vapply(
      species_name, function(s) paste(native_countries[[s]], collapse = ", "),
      character(1))
  ) |>
  dplyr::left_join(neo_counts_full |> dplyr::select(common_name, n_articles),
                   by = "common_name") |>
  dplyr::left_join(warming_results |> dplyr::select(common_name, ssp245_2041_2060),
                   by = "common_name")

readr::write_csv(table_s3_inputs, file.path(tab_dir, "tableS3_climate_inputs.csv"))


# ---- 9. Table S2: multi-scenario warming table ------------------------------
sci_names <- c(
  "fonio"             = "Digitaria exilis",
  "bambara groundnut" = "Vigna subterranea",
  "enset"             = "Ensete ventricosum",
  "spider plant"      = "Gynandropsis gynandra",
  "baobab"            = "Adansonia digitata",
  "tartary buckwheat" = "Fagopyrum tataricum",
  "greater yam"       = "Dioscorea alata",
  "rice bean"         = "Vigna umbellata",
  "breadfruit"        = "Artocarpus altilis",
  "canihua"           = "Chenopodium pallidicaule",
  "tarwi"             = "Lupinus mutabilis",
  "grain amaranth"    = "Amaranthus cruentus",
  "yacon"             = "Smallanthus sonchifolius",
  "silflower"         = "Silphium integrifolium",
  "field pennycress"  = "Thlaspi arvense"
)

# Sorted by SSP2-4.5 2041-2060, as stated in the Table S2 caption
plot_data <- warming_results |>
  dplyr::arrange(dplyr::desc(ssp245_2041_2060)) |>
  dplyr::mutate(
    common_cap = stringr::str_replace(stringr::str_to_sentence(common_name),
                                      "Canihua", "Ca\u00f1ihua"),
    sci_name   = sci_names[common_name],
    row_fill   = dplyr::case_when(
      region == "Africa"        ~ "#F5F5F5",
      region == "Asia/Pacific"  ~ "#FAFAFA",
      region == "Latin America" ~ "#F5F5F5",
      region == "North America" ~ "#FAFAFA"
    )
  ) |>
  dplyr::mutate(
    common_cap = factor(common_cap, levels = rev(common_cap)),
    sci_name   = factor(sci_name,   levels = rev(sci_name))
  )

n <- nrow(plot_data)
plot_data$y <- seq(n, 1)

region_bands <- plot_data |>
  dplyr::group_by(region) |>
  dplyr::summarise(
    ymin = min(y) - 0.5,
    ymax = max(y) + 0.5,
    fill = dplyr::first(row_fill)
  )

base_theme <- ggplot2::theme_void(base_size = 11) +
  ggplot2::theme(plot.margin = ggplot2::margin(t = 40, r = 2, b = 2, l = 2))

header_y <- n + 1.6
warm_min <- 1.0
warm_max <- ceiling(max(plot_data$ssp585_2081_2100, na.rm = TRUE))

make_warming_panel <- function(vals, header_label) {
  pd <- plot_data |>
    dplyr::mutate(val = vals,
                  label = ifelse(is.na(val), "NA", sprintf("%.2f\u00b0C", val)))
  ggplot2::ggplot(pd, ggplot2::aes(x = 0.5, y = y)) +
    ggplot2::annotate("rect",
      xmin = -Inf, xmax = Inf,
      ymin = region_bands$ymin, ymax = region_bands$ymax,
      fill = region_bands$fill, alpha = 1) +
    ggplot2::geom_tile(ggplot2::aes(fill = val), width = 0.82, height = 0.68) +
    ggplot2::scale_fill_gradient(
      low = "#FFF5F0", high = "#B2182B",
      limits = c(warm_min, warm_max), oob = scales::squish,
      na.value = "grey90", guide = "none") +
    ggplot2::geom_text(ggplot2::aes(label = label),
      size = 2.2, fontface = "bold", color = "grey10") +
    ggplot2::annotate("text", x = 0.5, y = header_y, label = header_label,
      hjust = 0.5, fontface = "bold", size = 2.4,
      color = "grey10", lineheight = 1.2) +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0.3, header_y + 0.5)) +
    base_theme
}

p_species <- ggplot2::ggplot(plot_data) +
  ggplot2::geom_rect(data = region_bands,
    ggplot2::aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = fill),
    inherit.aes = FALSE) +
  ggplot2::scale_fill_identity() +
  ggplot2::geom_text(ggplot2::aes(x = 0.5, y = y + 0.12, label = common_cap),
    hjust = 0.5, size = 3.0, fontface = "bold", color = "grey10") +
  ggplot2::geom_text(ggplot2::aes(x = 0.5, y = y - 0.25, label = sci_name),
    hjust = 0.5, size = 2.4, fontface = "italic", color = "grey45") +
  ggplot2::annotate("text", x = 0.5, y = header_y, label = "Species",
    hjust = 0.5, fontface = "bold", size = 3.4, color = "grey10") +
  ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  ggplot2::scale_y_continuous(limits = c(0.3, header_y + 0.5)) +
  base_theme

p_region <- ggplot2::ggplot(plot_data) +
  ggplot2::geom_rect(data = region_bands,
    ggplot2::aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = fill),
    inherit.aes = FALSE) +
  ggplot2::scale_fill_identity() +
  ggplot2::geom_text(ggplot2::aes(x = 0.5, y = y, label = as.character(region)),
    hjust = 0.5, size = 2.8, color = "grey30") +
  ggplot2::annotate("text", x = 0.5, y = header_y, label = "Region",
    hjust = 0.5, fontface = "bold", size = 3.4, color = "grey10") +
  ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  ggplot2::scale_y_continuous(limits = c(0.3, header_y + 0.5)) +
  base_theme

p_126_near <- make_warming_panel(plot_data$ssp126_2041_2060, "SSP1-2.6\n2041\u20132060")
p_245_near <- make_warming_panel(plot_data$ssp245_2041_2060, "SSP2-4.5\n2041\u20132060")
p_370_near <- make_warming_panel(plot_data$ssp370_2041_2060, "SSP3-7.0\n2041\u20132060")
p_585_near <- make_warming_panel(plot_data$ssp585_2041_2060, "SSP5-8.5\n2041\u20132060")
p_585_far  <- make_warming_panel(plot_data$ssp585_2081_2100, "SSP5-8.5\n2081\u20132100")

fig_table_s2 <- p_species + p_region +
  p_126_near + p_245_near + p_370_near + p_585_near + p_585_far +
  patchwork::plot_layout(widths = c(1.6, 0.8, 0.8, 0.8, 0.8, 0.8, 0.8)) +
  patchwork::plot_annotation(
    theme = ggplot2::theme(plot.margin = ggplot2::margin(10, 10, 10, 10))
  )

ggplot2::ggsave(file.path(fig_dir, "TableS2_growing_season_warming.png"),
  fig_table_s2, width = 13, height = 7, dpi = 300, bg = "white")
ggplot2::ggsave(file.path(fig_dir, "TableS2_growing_season_warming.pdf"),
  fig_table_s2, width = 13, height = 7, bg = "white")


# ---- 10. Summary -------------------------------------------------------------
rng <- c2_scores |> dplyr::filter(!is.na(ssp245_2041_2060))
cat("\nSSP2-4.5 2041-2060 range:",
    sprintf("%.2f", min(rng$ssp245_2041_2060)), "degC (",
    rng$common_name[which.min(rng$ssp245_2041_2060)], ") to",
    sprintf("%.2f", max(rng$ssp245_2041_2060)), "degC (",
    rng$common_name[which.max(rng$ssp245_2041_2060)], ")\n")

sink()
