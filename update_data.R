# ==============================================================================
# update_data.R  --  rebuild observations.csv straight from the iNaturalist API
# ==============================================================================
# Run this LOCALLY (RStudio: Source, or `Rscript update_data.R`), then re-deploy
# the app. It is NOT part of the deployed app.
#
# What it fixes compared with the web "Export" CSV:
#   * Taxonomy: kingdom -> species are rebuilt from each observation's full
#     ancestry via the /taxa endpoint, so taxon_phylum_name ... taxon_species_name
#     are filled whenever the observation is identified to that rank or below.
#   * Observation fields (phenology, habitus, IUCN, CITES, Indonesian protection
#     status, ...) are taken from the API's `ofvs` and written as the same
#     "field:<name in lowercase>" columns the app already reads.
#   * Optional fallback: when the "IUCN Redlist" observation field is blank, the
#     global IUCN status that iNaturalist stores on the taxon is used instead.
#
# Output: observations.csv with the same column names app.R expects.
#
# Usage:
#   source("update_data.R")                    # incremental update (fast)
#   Rscript update_data.R --full               # re-download everything
#
# Run with --full about once a month: incremental runs pick up new and edited
# observations, but cannot notice observations that were deleted or removed
# from the project.
#
# NOTE: written without being able to reach the iNaturalist API from the
# authoring environment, so run it once and check the summary it prints at
# the end (see "SANITY CHECK") before you deploy.
# ==============================================================================

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(tibble)
})

# ── Settings ─────────────────────────────────────────────────────────────────
PROJECT_SLUG   <- "kebun-raya-universitas-andalas"
OUT_CSV        <- "observations.csv"
CACHE_DIR      <- "cache"                         # keep this OUT of the deployed bundle
OBS_CACHE      <- file.path(CACHE_DIR, "observations_raw.rds")
TAXA_CACHE     <- file.path(CACHE_DIR, "taxa.rds")
TAXA_MAX_AGE_D <- 30        # re-download taxon names/ranks after this many days
USE_TAXON_IUCN_FALLBACK <- TRUE
FULL <- "--full" %in% commandArgs(trailingOnly = TRUE)

API  <- "https://api.inaturalist.org/v1"
RANKS <- c("kingdom", "phylum", "class", "order", "family", "genus", "species")
IUCN_CODES <- c("EX", "EW", "CR", "EN", "VU", "NT", "LC", "DD", "NE")

dir.create(CACHE_DIR, showWarnings = FALSE)

# ── Small helpers ────────────────────────────────────────────────────────────
g <- function(x, default = NA) {
  if (is.null(x) || length(x) == 0) default else x[[1]]
}

# iNaturalist asks for <= 60 requests/minute; ~1 request per 1.1 s stays safe.
inat_get <- function(url, query = list()) {
  Sys.sleep(1.1)
  req <- request(url) |>
    req_user_agent("HPPB-Biodiversity-Dashboard (Universitas Andalas)") |>
    req_retry(max_tries = 5, backoff = function(i) 5 * i)
  if (length(query) > 0) req <- req_url_query(req, !!!query)
  req |> req_perform() |> resp_body_json(simplifyVector = FALSE)
}

# ── 1) Observations ──────────────────────────────────────────────────────────
fetch_observations <- function(updated_since = NULL) {
  out <- list()
  id_above <- 0
  repeat {
    q <- list(project_id = PROJECT_SLUG, per_page = 200, order_by = "id",
              order = "asc", id_above = id_above, locale = "en")
    if (!is.null(updated_since)) q$updated_since <- updated_since
    res <- inat_get(paste0(API, "/observations"), q)
    r <- res$results
    if (length(r) == 0) break
    out <- c(out, r)
    id_above <- max(vapply(r, function(x) as.numeric(x$id), numeric(1)))
    message(sprintf("  fetched %d observations (total so far, of %s)",
                    length(out), format(res$total_results, big.mark = ",")))
    if (length(r) < 200) break
  }
  out
}

parse_obs <- function(o) {
  tx  <- o$taxon
  loc <- g(o$location, NA_character_)
  ll  <- if (is.na(loc)) c(NA_real_, NA_real_) else as.numeric(strsplit(loc, ",")[[1]])

  photo <- if (length(o$photos) > 0) g(o$photos[[1]]$url, NA_character_) else NA_character_
  if (!is.na(photo)) photo <- sub("/square\\.", "/medium.", photo)

  # Global IUCN status stored on the taxon (place-specific statuses ignored)
  iucn_taxon <- NA_character_
  cs <- tx$conservation_status
  if (!is.null(cs) && is.null(cs$place_id) &&
      grepl("IUCN", g(cs$authority, ""), ignore.case = TRUE)) {
    st <- toupper(g(cs$status, ""))
    if (st %in% IUCN_CODES) iucn_taxon <- st
  }

  base <- list(
    id                   = as.numeric(o$id),
    observed_on          = g(o$observed_on, NA_character_),
    user_login           = g(o$user$login, NA_character_),
    user_name            = g(o$user$name, NA_character_),
    quality_grade        = g(o$quality_grade, NA_character_),
    url                  = paste0("https://www.inaturalist.org/observations/", o$id),
    image_url            = photo,
    latitude             = ll[1],
    longitude            = ll[2],
    positional_accuracy  = as.numeric(g(o$positional_accuracy, NA_real_)),
    coordinates_obscured = g(o$obscured, NA),
    captive_cultivated   = g(o$captive, NA),
    place_guess          = g(o$place_guess, NA_character_),
    species_guess        = g(o$species_guess, NA_character_),
    scientific_name      = g(tx$name, NA_character_),
    common_name          = g(tx$preferred_common_name, NA_character_),
    iconic_taxon_name    = g(tx$iconic_taxon_name, NA_character_),
    taxon_id             = as.numeric(g(tx$id, NA_real_)),
    taxon_rank           = g(tx$rank, NA_character_),
    ancestor_ids         = if (is.null(tx$ancestor_ids)) NA_character_
                           else paste(unlist(tx$ancestor_ids), collapse = ","),
    iucn_taxon           = iucn_taxon
  )

  # Observation fields -> "field:<lowercase name>" (same header style as the CSV export)
  fields <- list()
  for (f in o$ofvs) {
    nm  <- paste0("field:", tolower(trimws(g(f$name, ""))))
    val <- as.character(g(f$value, NA_character_))
    if (!is.na(val) && nzchar(val)) fields[[nm]] <- c(fields[[nm]], val)
  }
  fields <- lapply(fields, function(v) paste(unique(v), collapse = "; "))

  as_tibble(c(base, fields), .name_repair = "minimal")
}

old <- NULL
last_run <- NULL
if (!FULL && file.exists(OBS_CACHE)) {
  cached   <- readRDS(OBS_CACHE)
  old      <- cached$data
  last_run <- cached$last_run
}

if (is.null(old)) {
  message("Full download of project '", PROJECT_SLUG, "' ...")
  raw <- fetch_observations()
} else {
  since <- format(last_run - 24 * 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  message("Incremental update: observations changed since ", since, " ...")
  raw <- fetch_observations(updated_since = since)
}

new_rows <- if (length(raw) > 0) bind_rows(lapply(raw, parse_obs)) else NULL

obs <- if (is.null(old)) new_rows else
  bind_rows(filter(old, !(id %in% new_rows$id)), new_rows)
if (is.null(obs) || nrow(obs) == 0) stop("No observations were returned by the API.")

saveRDS(list(last_run = Sys.time(), data = obs), OBS_CACHE)
message("Observations in cache: ", nrow(obs))

# ── 2) Taxonomy (full ancestry -> kingdom..species names) ────────────────────
all_anc <- obs$ancestor_ids[!is.na(obs$ancestor_ids)] |>
  strsplit(",") |> unlist() |> as.numeric() |> unique()

taxa <- tibble(taxon_id = numeric(), name = character(), rank = character())
if (!FULL && file.exists(TAXA_CACHE)) {
  tc <- readRDS(TAXA_CACHE)
  age_days <- as.numeric(difftime(Sys.time(), tc$time, units = "days"))
  if (age_days <= TAXA_MAX_AGE_D) taxa <- tc$taxa
}

missing_ids <- setdiff(all_anc, taxa$taxon_id)
if (length(missing_ids) > 0) {
  message("Fetching ", length(missing_ids), " taxa (name + rank) ...")
  chunks <- split(missing_ids, ceiling(seq_along(missing_ids) / 30))   # API max = 30 ids
  got <- map_dfr(seq_along(chunks), function(i) {
    if (i %% 10 == 1) message(sprintf("  taxa batch %d / %d", i, length(chunks)))
    res <- inat_get(paste0(API, "/taxa/", paste(chunks[[i]], collapse = ",")),
                    list(locale = "en"))
    map_dfr(res$results, function(t) {
      tibble(taxon_id = as.numeric(t$id), name = g(t$name, NA_character_),
             rank = g(t$rank, NA_character_))
    })
  })
  taxa <- bind_rows(taxa, got) |> distinct(taxon_id, .keep_all = TRUE)
  saveRDS(list(time = Sys.time(), taxa = taxa), TAXA_CACHE)
}

lineage <- obs |>
  select(id, ancestor_ids) |>
  filter(!is.na(ancestor_ids)) |>
  separate_rows(ancestor_ids, sep = ",") |>
  mutate(taxon_id = as.numeric(ancestor_ids)) |>
  inner_join(taxa, by = "taxon_id") |>
  filter(rank %in% RANKS) |>
  select(id, rank, name) |>
  pivot_wider(names_from = rank, values_from = name,
              values_fn = dplyr::first, names_prefix = "taxon_")

for (r in RANKS) {
  col <- paste0("taxon_", r)
  if (!col %in% names(lineage)) lineage[[col]] <- NA_character_
}
lineage <- lineage |>
  rename_with(~ paste0(.x, "_name"), all_of(paste0("taxon_", RANKS)))

obs <- obs |>
  select(-any_of(paste0("taxon_", RANKS, "_name"))) |>
  left_join(lineage, by = "id")

# ── 3) IUCN fallback from the taxon record ───────────────────────────────────
iucn_col <- "field:iucn redlist"
if (!iucn_col %in% names(obs)) obs[[iucn_col]] <- NA_character_
if (USE_TAXON_IUCN_FALLBACK) {
  blank <- is.na(obs[[iucn_col]]) | obs[[iucn_col]] == ""
  obs[[iucn_col]][blank] <- obs$iucn_taxon[blank]
}

# Make sure every field column the app reads exists (blank if nobody filled it in)
expected_fields <- c(
  "field:fern phenology", "field:flowering phenology", "field:flowering phenology cycle",
  "field:habitat (s afr)",
  "field:plant phenology->most common flowering/fruiting reproductive stage",
  "field:seed behavior", "field:sex", "field:plant growth habitus",
  "field:iucn redlist", "field:indonesian protection status", "field:cites appendix"
)
for (f in setdiff(expected_fields, names(obs))) obs[[f]] <- NA_character_

# ── 4) Write observations.csv ────────────────────────────────────────────────
front <- c("id", "observed_on", "user_login", "user_name", "quality_grade", "url",
           "image_url", "latitude", "longitude", "positional_accuracy",
           "coordinates_obscured", "captive_cultivated", "place_guess",
           "species_guess", "scientific_name", "common_name", "iconic_taxon_name",
           "taxon_id", "taxon_rank", paste0("taxon_", RANKS, "_name"))
out <- obs |>
  select(any_of(front), starts_with("field:")) |>
  arrange(id)

write_csv(out, OUT_CSV, na = "")
message("Wrote ", nrow(out), " rows x ", ncol(out), " columns to ", OUT_CSV)

# ── SANITY CHECK ─────────────────────────────────────────────────────────────
pct <- function(x) sprintf("%.1f%%", 100 * mean(!(is.na(x) | x == "")))
cat("\n--- SANITY CHECK (share of rows that have a value) ---\n")
for (cn in c("taxon_kingdom_name", "taxon_class_name", "taxon_order_name",
             "taxon_family_name", "taxon_genus_name", "taxon_species_name",
             expected_fields)) {
  cat(sprintf("%-75s %s\n", cn, pct(out[[cn]])))
}
cat("\nCompare these numbers with your last manual export: family/species should be\n",
    "equal or higher, and each 'field:' column should match what you see on iNaturalist.\n", sep = "")
