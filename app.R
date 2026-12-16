# ==============================================================================
# HPPB BIODIVERSITY
# Biodiversity Dashboard — HPPB Universitas Andalas, Padang
# Data source: iNaturalist observations export (observations.csv)
# R Shiny | bslib + leaflet + plotly + vegan + DT
# ==============================================================================
#
# HOW TO USE
# 1) Save this file (renamed to app.R when deploying) next to "observations.csv".
#    They must be in the same folder.
# 2) Run this script in RStudio (Run App). Any missing packages are installed
#    automatically the first time it runs.
# 3) Deploying to shinyapps.io: keep DATA_PATH as the relative "observations.csv"
#    below — don't hardcode a local absolute path, since it won't exist on the
#    server and rsconnect will flag it as outside the project directory.
# ==============================================================================

# ── Packages ──────────────────────────────────────────────────────────────────
# NOTE: each package is loaded with its own explicit library() call below.
# rsconnect's dependency scanner reliably detects packages only when they
# appear in a direct, literal library(pkgname) call — loading them indirectly
# through a character vector + lapply()/character.only (as this script used
# to do) can cause some packages to silently NOT get bundled, producing
# "there is no package called 'x'" errors at runtime even after a successful
# deploy. install.packages() below still uses the vector, but that's fine
# since it only ever runs locally (see interactive() check) and isn't part
# of what rsconnect needs to statically detect.
packages <- c("shiny", "bslib", "dplyr", "tidyr", "readr", "stringr", "tibble",
              "vegan", "leaflet", "plotly", "DT", "lubridate", "scales", "htmltools", "sf")
if (interactive()) {
  to_install <- setdiff(packages, rownames(installed.packages()))
  if (length(to_install) > 0) install.packages(to_install)
}

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(tibble)
library(vegan)
library(leaflet)
library(plotly)
library(DT)
library(lubridate)
library(scales)
library(htmltools)
library(sf)

# ── Guard against masked functions ──────────────────────────────────────────
# jsonlite also exports a function called validate(). If jsonlite gets attached
# after shiny (by another package, or by something run earlier in the same R
# session), it silently masks shiny::validate() and every validate(need(...))
# below fails with "is.character(txt) is not TRUE". Pin the shiny versions.
validate <- shiny::validate
need     <- shiny::need

# ── Data location ─────────────────────────────────────────────────────────────
# On shinyapps.io (and for local use), "observations.csv" simply needs to sit
# in the same folder as app.R. If you're running this locally and prefer to
# keep the CSV somewhere else on your own machine, edit DATA_PATH below to an
# absolute path — but leave it as the relative "observations.csv" before
# deploying, since a hardcoded local path won't exist on the server and
# rsconnect will flag/skip it as being outside the project directory.
# Example for local use only:
#   DATA_PATH <- "D:/alponsin/HPPB/biodiversity KRU/observations.csv"
DATA_PATH <- "observations.csv"

if (!file.exists(DATA_PATH)) {
  stop(
    "Data file not found. Make sure 'observations.csv' is in the same folder ",
    "as this script, or update the DATA_PATH variable above to its location."
  )
}

# ── Border/boundary polygons (Arboretum, HPPB, KTO) ────────────────────────
# "kru_test.shp" (with its .shx/.dbf/.prj/.cpg siblings) needs to sit in the
# same folder as app.R, exactly like observations.csv above. The shapefile's
# attribute table has a "Nama_Lokas" column with 3 polygons: "Arboretum",
# "HPPB", and "KTO" — all three are drawn as boundary outlines on the map.
# The source .prj is EPSG:3857 (Web Mercator); leaflet needs plain lat/lon
# (EPSG:4326), so it's reprojected right after reading.
#
# border_load_msg stays NULL on success. If it's non-NULL, the server shows a
# notification banner explaining exactly why the border layer is missing
# (wrong folder, file not found, package not installed, corrupt file, etc.)
# instead of silently drawing a map with no boundary.
BORDER_SHP <- "kru_test.shp"

hppb_border      <- NULL
border_load_msg  <- NULL

if (!file.exists(BORDER_SHP)) {
  border_load_msg <- paste0(
    "Border shapefile not found at '", file.path(getwd(), BORDER_SHP), "'. ",
    "Make sure kru_test.shp, .shx, .dbf, .prj and .cpg are ALL in the same ",
    "folder as app.R (not just kru_test.shp alone)."
  )
  message(border_load_msg)
} else {
  tryCatch({
    hppb_border <- sf::st_read(BORDER_SHP, quiet = TRUE) |> sf::st_transform(4326)
    # Shapefile .dbf stores text in fixed-width fields padded with trailing
    # spaces (e.g. "HPPB           "), so without trimming, "HPPB" would
    # never match "HPPB           " and the polygon would silently fail to
    # get a colour/legend entry — trim it right away to avoid that trap.
    hppb_border$Nama_Lokas <- trimws(hppb_border$Nama_Lokas)
    message(
      "Loaded ", nrow(hppb_border), " boundary polygon(s) from ", BORDER_SHP,
      ": ", paste(hppb_border$Nama_Lokas, collapse = ", ")
    )
  }, error = function(e) {
    border_load_msg <<- paste0("Failed to read border shapefile: ", conditionMessage(e))
    message(border_load_msg)
  })
}

# ── Rivers & tracks (Sungai.shp, track1/2/3.shp) ────────────────────────────
# Same folder-placement rule as the border shapefile above: each of these
# needs its companion files (.shx, .dbf, .prj, .cpg) sitting right next to
# app.R for a normal read. The versions currently supplied only include the
# bare .shp, so SHAPE_RESTORE_SHX below lets GDAL rebuild a missing .shx on
# the fly — but a missing .dbf still means no attribute columns (just the
# line geometry), and a missing .prj means GDAL can't tell what coordinate
# system it's in. Their coordinates already look like plain lat/lon degrees
# (not the Web Mercator kru_test.shp uses), so if a layer comes back with no
# CRS set, EPSG:4326 is assumed rather than left undefined.
Sys.setenv(SHAPE_RESTORE_SHX = "YES")

read_line_layer <- function(path, label) {
  if (!file.exists(path)) {
    msg <- paste0(label, " not found at '", file.path(getwd(), path), "'.")
    message(msg)
    return(list(data = NULL, msg = msg))
  }
  tryCatch({
    d <- sf::st_read(path, quiet = TRUE)
    # Some tracks (e.g. track2/track3) carry a Z (elevation) dimension while
    # others don't — mixing XY and XYZ geometries in the same sf column
    # breaks dplyr::bind_rows(), and leaflet ignores Z anyway, so drop it
    # uniformly here.
    d <- sf::st_zm(d, drop = TRUE, what = "ZM")
    if (is.na(sf::st_crs(d))) sf::st_crs(d) <- 4326
    d <- sf::st_transform(d, 4326)
    message("Loaded ", label, ": ", nrow(d), " feature(s) from ", path)
    list(data = d, msg = NULL)
  }, error = function(e) {
    msg <- paste0("Failed to read ", label, " ('", path, "'): ", conditionMessage(e))
    message(msg)
    list(data = NULL, msg = msg)
  })
}

river_res  <- read_line_layer("Sungai.shp", "Sungai (river)")
track1_res <- read_line_layer("track1.shp", "Track 1")
track2_res <- read_line_layer("track2.shp", "Track 2")
track3_res <- read_line_layer("track3.shp", "Track 3")

river_layer   <- river_res$data
tracks_layer  <- dplyr::bind_rows(
  if (!is.null(track1_res$data)) dplyr::mutate(track1_res$data, track_name = "Track 1"),
  if (!is.null(track2_res$data)) dplyr::mutate(track2_res$data, track_name = "Track 2"),
  if (!is.null(track3_res$data)) dplyr::mutate(track3_res$data, track_name = "Track 3")
)
if (nrow(tracks_layer) == 0) tracks_layer <- NULL

line_load_msgs <- Filter(Negate(is.null),
                         list(river_res$msg, track1_res$msg, track2_res$msg, track3_res$msg))

# ==============================================================================
# COLORS & THEME
# ==============================================================================

forest_green  <- "#1B4332"
mid_green     <- "#2D6A4F"
light_green   <- "#52B788"
cream         <- "#F5F0E8"
cream_dark    <- "#EDE8DC"
earthy_brown  <- "#6B4226"
earthy_light  <- "#A0522D"
text_dark     <- "#1A1A2E"
text_muted    <- "#6B7280"
accent_gold   <- "#D4A017"
accent_red    <- "#C0392B"

# Distinct outline colour per location so all three boundary polygons are
# easy to tell apart on the map (defined here, right after the base palette
# above, since it references those hex values).
location_colors <- c(
  "HPPB"      = accent_gold,
  "Arboretum" = mid_green,
  "KTO"       = accent_red
)

# Colours for the river line and each track line.
river_color   <- "#1E88E5"  # blue
track_colors  <- c(
  "Track 1" = "#8E24AA",  # purple
  "Track 2" = "#FB8C00",  # orange
  "Track 3" = "#00897B"   # teal
)

# Color palette for taxon groups (iconic_taxon_name)
taxon_colors <- c(
  "Insecta"        = "#D4A017",
  "Plantae"        = "#2D6A4F",
  "Arachnida"      = "#6B4226",
  "Fungi"          = "#8E44AD",
  "Amphibia"       = "#2E86C1",
  "Reptilia"       = "#16A085",
  "Aves"           = "#C0392B",
  "Animalia"       = "#7F8C8D",
  "Mammalia"       = "#A0522D",
  "Actinopterygii" = "#3498DB",
  "Mollusca"       = "#E67E22",
  "Protozoa"       = "#95A5A6",
  "Unknown"        = "#BDC3C7"
)

taxon_labels <- c(
  "Insecta"        = "\U0001F98B Insects",
  "Plantae"        = "\U0001F33F Plants",
  "Arachnida"      = "\U0001F577\uFE0F Arachnids",
  "Fungi"          = "\U0001F344 Fungi",
  "Amphibia"       = "\U0001F438 Amphibians",
  "Reptilia"       = "\U0001F98E Reptiles",
  "Aves"           = "\U0001F426 Birds",
  "Animalia"       = "\U0001F43E Other Animals",
  "Mammalia"       = "\U0001F412 Mammals",
  "Actinopterygii" = "\U0001F41F Fish",
  "Mollusca"       = "\U0001F40C Molluscs",
  "Protozoa"       = "\U0001F52C Protozoa",
  "Unknown"        = "\u2753 Unknown"
)

month_labels <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
weekday_labels <- c("Sunday","Monday","Tuesday","Wednesday","Thursday","Friday","Saturday")

grade_labels <- c(
  "research" = "Research Grade",
  "needs_id" = "Needs ID",
  "casual"   = "Casual"
)
grade_colors <- c(
  "Research Grade" = "#1B4332",
  "Needs ID"        = "#D4A017",
  "Casual"          = "#A0522D"
)

# IUCN Red List categories: full label + a red(threatened)->green(safe) scale.
# Categories not observed in the data simply won't appear in the chart/picker.
iucn_labels <- c(
  "EX" = "EX \u2014 Extinct",
  "EW" = "EW \u2014 Extinct in the Wild",
  "CR" = "CR \u2014 Critically Endangered",
  "EN" = "EN \u2014 Endangered",
  "VU" = "VU \u2014 Vulnerable",
  "NT" = "NT \u2014 Near Threatened",
  "LC" = "LC \u2014 Least Concern",
  "DD" = "DD \u2014 Data Deficient",
  "NE" = "NE \u2014 Not Evaluated",
  "Not Assessed" = "Not Assessed"
)
iucn_colors <- c(
  "EX" = "#4A0404", "EW" = "#6B0F0F", "CR" = "#C0392B", "EN" = "#E67E22",
  "VU" = "#D4A017", "NT" = "#F4D03F", "LC" = "#2D6A4F", "DD" = "#7F8C8D",
  "NE" = "#95A5A6", "Not Assessed" = "#BDC3C7"
)
# Plain-language definition of each IUCN Red List category, shown alongside
# the short label once a person picks a specific status in the "Select IUCN
# Status for Detail" panel. "Not Assessed" here means the observation simply
# hasn't been annotated with an IUCN status yet in this dataset (not that the
# species itself is safe).
iucn_descriptions <- c(
  "EX" = "No known individuals left alive anywhere.",
  "EW" = "Surviving only in captivity or as unnatural populations well outside its historic native range.",
  "CR" = "Facing an extremely high risk of extinction in the wild.",
  "EN" = "Facing a very high risk of extinction in the wild.",
  "VU" = "Facing a high risk of endangerment and decline in the wild.",
  "NT" = "Close to qualifying for a threatened category in the near future.",
  "LC" = "Widespread, abundant, and at lowest risk.",
  "DD" = "Not enough information exists to make a risk judgment.",
  "NE" = "Not yet checked against the formal IUCN Red List criteria.",
  "Not Assessed" = "This record hasn't been annotated with an IUCN Red List status yet in this dataset."
)
habitus_colors <- c(
  "Tree" = "#1B4332", "Shrub" = "#52B788", "Herb" = "#D4A017",
  "Liana/Vine" = "#8E44AD", "Grass" = "#A0522D", "Fern" = "#00897B",
  "Climber/Vine" = "#C471ED", "Hollow Culm" = "#F39C12", "Solid Culm" = "#935116",
  "Not Known" = "#BDC3C7"
)

# CITES appendix categories (I = most restricted -> not listed).
cites_colors <- c(
  "Appendix I"   = "#C0392B",
  "Appendix II"  = "#D4A017",
  "Appendix III" = "#F4D03F",
  "Not Listed"   = "#2D6A4F",
  "Not Known" = "#BDC3C7"
)

# Indonesian protection status: any explicit "protected" wording gets a
# warning colour; "Not Protected" is green; unfilled stays neutral grey.
indo_protect_colors <- c(
  "Protected"     = "#C0392B",
  "Not Protected" = "#2D6A4F",
  "Not Known" = "#BDC3C7"
)

# Spare palette for any category value that shows up in the data but isn't
# one of the hand-picked colours above (e.g. a "plant growth habitus" value
# that doesn't exactly match "Hollow Culm"/"Solid Culm" etc.). Without this,
# every unmatched category used to fall back to the same grey, so different
# categories (like "Culm" and "Hollow Culm") could end up visually identical
# in both the donut chart and the map legend.
.extra_category_palette <- c(
  "#2A9D8F", "#E76F51", "#264653", "#E9C46A", "#8AB17D",
  "#F4A261", "#457B9D", "#B5838D", "#6D6875", "#3D5A80",
  "#EE6C4D", "#98C1D9", "#5F0F40", "#9A031E", "#0F4C5C",
  "#7209B7", "#4361EE", "#F72585", "#4CC9F0", "#606C38"
)

# Builds a complete, collision-free colour lookup for every category value
# actually present in `categories`: known categories keep their hand-picked
# colour from `known_colors`, and any category NOT in `known_colors` gets its
# own distinct colour from .extra_category_palette instead of all being
# lumped into the same grey. This guarantees the legend always has one
# colour per category, no matter how many categories the data contains.
assign_status_colors <- function(categories, known_colors, grey = "#BDC3C7") {
  cats <- unique(as.character(categories))
  cats <- cats[!is.na(cats)]
  out  <- setNames(rep(NA_character_, length(cats)), cats)
  
  matched <- intersect(cats, names(known_colors))
  out[matched] <- known_colors[matched]
  
  remaining <- cats[is.na(out)]
  if (length(remaining) > 0) {
    pal <- rep(.extra_category_palette, length.out = length(remaining))
    out[remaining] <- pal
  }
  out
}

hppb_theme <- bs_theme(
  version      = 5,
  bg           = cream,
  fg           = text_dark,
  primary      = forest_green,
  secondary    = mid_green,
  success      = light_green,
  warning      = accent_gold,
  danger       = accent_red,
  base_font    = font_google("Inter"),
  heading_font = font_google("Inter", wght = "700"),
  code_font    = font_google("Source Code Pro"),
  bootswatch   = NULL
) |>
  bs_add_rules("
    body { background: #F5F0E8; }
    .navbar { background: linear-gradient(135deg, #1B4332 0%, #2D6A4F 100%) !important; border-bottom: 3px solid #D4A017; }
    .navbar-brand { font-weight: 700; font-size: 1.1rem; color: #F5F0E8 !important; letter-spacing: 0.5px; }
    .nav-link { color: rgba(245,240,232,0.85) !important; font-weight: 500; }
    .nav-link.active, .nav-link:hover { color: #D4A017 !important; }
    .kpi-card { background: #fff; border-radius: 16px; padding: 1.2rem 1.4rem; border-left: 5px solid #52B788; box-shadow: 0 4px 20px rgba(27,67,50,0.10); transition: transform 0.2s; position:relative; min-height: 108px; }
    .kpi-card:hover { transform: translateY(-3px); box-shadow: 0 8px 30px rgba(27,67,50,0.15); }
    .kpi-value { font-size: 1.9rem; font-weight: 800; color: #1B4332; line-height: 1; }
    .kpi-label { font-size: 0.78rem; color: #6B7280; text-transform: uppercase; letter-spacing: 0.8px; margin-top: 0.35rem; }
    .kpi-icon { font-size: 2rem; opacity: 0.18; position: absolute; right: 1rem; top: 50%; transform: translateY(-50%); }
    .section-header { background: linear-gradient(135deg, #1B4332, #2D6A4F); color: #F5F0E8; border-radius: 12px; padding: 0.9rem 1.4rem; margin-bottom: 1.2rem; font-weight: 700; font-size: 1.05rem; display: flex; align-items: center; gap: 0.6rem; }
    .card { border-radius: 14px !important; border: none !important; box-shadow: 0 3px 16px rgba(27,67,50,0.09) !important; }
    .card-header { background: transparent !important; border-bottom: 1px solid #EDE8DC !important; font-weight: 600; color: #1B4332; }
    .status-badge { display: inline-block; padding: 0.35rem 0.9rem; border-radius: 999px; font-weight: 700; font-size: 0.8rem; }
    .status-kritis { background: #FDECEA; color: #C0392B; border: 1.5px solid #E74C3C; }
    .status-moderat { background: #FFF8E1; color: #D4A017; border: 1.5px solid #F4C430; }
    .status-baik    { background: #E8F5E9; color: #1B4332; border: 1.5px solid #52B788; }
    .filter-panel { background: #fff; border-radius: 14px; padding: 1.1rem 1.2rem; box-shadow: 0 3px 16px rgba(27,67,50,0.09); margin-bottom: 1.2rem; }
    .footer-bar { background: #1B4332; color: rgba(245,240,232,0.7); padding: 0.7rem 2rem; font-size: 0.8rem; margin-top: 2rem; border-radius: 10px; text-align: center; }
    .selectize-input { border-radius: 8px !important; }
    .form-control { border-radius: 8px !important; border-color: #D1D5DB !important; }
    .btn-primary { background: #1B4332 !important; border-color: #1B4332 !important; border-radius: 8px !important; font-weight: 600 !important; }
    .btn-outline-secondary { border-radius: 8px !important; }
    .dataTables_wrapper { font-size: 0.86rem; }
    .obs-thumb { width: 54px; height: 54px; object-fit: cover; border-radius: 8px; }
    .value-note { font-size: 0.78rem; color: #6B7280; }
    .view-toggle { display: flex; justify-content: flex-end; margin-bottom: 0.6rem; }
    .card-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(230px, 1fr)); gap: 1rem; }
    .card-grid-item { background: #fff; border-radius: 14px; overflow: hidden; box-shadow: 0 3px 16px rgba(27,67,50,0.09); transition: transform 0.15s, box-shadow 0.15s; }
    .card-grid-item:hover { transform: translateY(-3px); box-shadow: 0 8px 26px rgba(27,67,50,0.15); }
    .card-grid-img { width: 100%; height: 150px; object-fit: cover; display: block; background: #EDE8DC; }
    .card-grid-img-placeholder { width: 100%; height: 150px; display: flex; align-items: center; justify-content: center; background: #EDE8DC; font-size: 2.2rem; }
    .card-grid-body { padding: 0.75rem 0.95rem 0.9rem; }
    .card-grid-title { font-weight: 700; color: #1B4332; font-size: 0.92rem; margin-bottom: 0.25rem; line-height: 1.25; }
    .card-grid-meta { font-size: 0.78rem; color: #6B7280; line-height: 1.55; margin-bottom: 0.4rem; }
    .card-grid-link { font-size: 0.8rem; font-weight: 700; color: #1B4332; text-decoration: none; }
    .card-grid-link:hover { text-decoration: underline; }
    .grid-summary { text-align: center; font-size: 0.78rem; color: #6B7280; margin-top: 1rem; margin-bottom: 0.4rem; }
    .grid-pagination { display: flex; justify-content: center; align-items: center; gap: 0.3rem; flex-wrap: wrap; margin-top: 0.3rem; }
    .grid-page-btn { border: 1px solid #D1D5DB; background: #fff; color: #1B4332; border-radius: 8px; padding: 0.35rem 0.7rem; font-size: 0.82rem; cursor: pointer; min-width: 2.2rem; }
    .grid-page-btn:hover:not(.disabled):not(.active) { background: #F5F0E8; border-color: #52B788; }
    .grid-page-btn.active { background: #1B4332; color: #fff; border-color: #1B4332; font-weight: 700; cursor: default; }
    .grid-page-btn.disabled { opacity: 0.4; cursor: not-allowed; }
    .grid-page-nav { font-weight: 600; }
    .grid-page-ellipsis { padding: 0 0.3rem; color: #6B7280; }
  ")

# ==============================================================================
# LOAD & CLEAN DATA
# ==============================================================================

load_obs_data <- function(path) {
  df <- read_csv(path, show_col_types = FALSE, guess_max = 20000)
  
  # Some phenology/trait fields are iNaturalist "observation fields" with
  # punctuation-heavy names (colons, parentheses, "->", "?"). Pull them out
  # safely first so a re-exported CSV missing one of these columns doesn't
  # break the app — missing columns just become all-NA instead of erroring.
  safe_col <- function(d, name) {
    if (name %in% names(d)) as.character(d[[name]]) else rep(NA_character_, nrow(d))
  }
  .fern_raw           <- safe_col(df, "field:fern phenology")
  .flowering_raw      <- safe_col(df, "field:flowering phenology")
  .flowering_cyc_raw  <- safe_col(df, "field:flowering phenology cycle")
  .habitat_safr_raw   <- safe_col(df, "field:habitat (s afr)")
  .repro_stage_raw    <- safe_col(df, "field:plant phenology->most common flowering/fruiting reproductive stage")
  .seed_behavior_raw  <- safe_col(df, "field:seed behavior")
  .sex_raw            <- safe_col(df, "field:sex")
  .habitus_raw        <- trimws(safe_col(df, "field:plant growth habitus"))
  .iucn_raw           <- safe_col(df, "field:iucn redlist")
  .indo_protect_raw   <- safe_col(df, "field:indonesian protection status")
  .cites_raw          <- safe_col(df, "field:cites appendix")
  
  df <- df %>%
    mutate(
      observed_on   = suppressWarnings(as.Date(observed_on)),
      taxon_group   = ifelse(is.na(iconic_taxon_name) | iconic_taxon_name == "",
                             "Unknown", iconic_taxon_name),
      species       = ifelse(!is.na(scientific_name) & scientific_name != "",
                             scientific_name,
                             ifelse(!is.na(species_guess) & species_guess != "",
                                    species_guess, "Unidentified")),
      # TRUE species-level identification only (iNaturalist's taxon_species_name is
      # populated only when the observation is identified down to species/subspecies;
      # scientific_name alone can also hold genus-, family-, or order-level IDs).
      species_id    = ifelse(!is.na(taxon_species_name) & taxon_species_name != "",
                             scientific_name, NA_character_),
      common_nm     = ifelse(!is.na(common_name) & common_name != "", common_name, NA),
      display_name  = ifelse(!is.na(common_nm), paste0(common_nm, " (", species, ")"), species),
      genus_nm      = ifelse(!is.na(taxon_genus_name) & taxon_genus_name != "",
                             taxon_genus_name, "Unknown"),
      family        = ifelse(!is.na(taxon_family_name) & taxon_family_name != "",
                             taxon_family_name, "Unknown"),
      order_nm      = ifelse(!is.na(taxon_order_name) & taxon_order_name != "",
                             taxon_order_name, "Unknown"),
      class_nm      = ifelse(!is.na(taxon_class_name) & taxon_class_name != "",
                             taxon_class_name, "Unknown"),
      phylum_nm     = ifelse(!is.na(taxon_phylum_name) & taxon_phylum_name != "",
                             taxon_phylum_name, "Unknown"),
      kingdom_nm    = ifelse(!is.na(taxon_kingdom_name) & taxon_kingdom_name != "",
                             taxon_kingdom_name, "Unknown"),
      observer      = ifelse(!is.na(user_name) & user_name != "", user_name, user_login),
      grade_label   = recode(quality_grade, !!!grade_labels, .default = "Other"),
      captive       = tolower(as.character(captive_cultivated)) %in% c("true", "1", "t"),
      yr            = year(observed_on),
      mo_num        = month(observed_on),
      mo_label      = factor(month_labels[mo_num], levels = month_labels),
      wd_num        = as.integer(format(observed_on, "%u")),  # 1=Mon..7=Sun (ISO)
      wd_label      = factor(c(weekday_labels[2:7], weekday_labels[1])[wd_num],
                             levels = c(weekday_labels[2:7], weekday_labels[1])),
      has_coord     = !is.na(latitude) & !is.na(longitude),
      has_photo     = !is.na(image_url) & image_url != "",
      
      # ── Phenology & trait fields ─────────────────────────────────────────
      fern_phenology       = na_if(.fern_raw, ""),
      flowering_phenology  = na_if(.flowering_raw, ""),
      flowering_cycle      = na_if(.flowering_cyc_raw, ""),
      habitat_safr         = na_if(.habitat_safr_raw, ""),
      repro_stage          = na_if(.repro_stage_raw, ""),
      seed_behavior        = na_if(.seed_behavior_raw, ""),
      sex_field            = na_if(.sex_raw, ""),
      has_phenology        = !is.na(fern_phenology) |
        !is.na(flowering_phenology) | !is.na(flowering_cycle) |
        !is.na(habitat_safr) | !is.na(repro_stage) |
        !is.na(seed_behavior) | !is.na(sex_field),

      # ── Habitus & conservation status fields ─────────────────────────────
      # These are optional iNaturalist observation fields, so most rows have
      # them blank. Blanks are grouped into an explicit "Not Known" /
      # "Not Assessed" bucket (rather than dropped) so the tab still shows
      # every observation, and it's obvious how much of the dataset actually
      # has this trait recorded.
      habitus       = ifelse(!is.na(na_if(.habitus_raw, "")), .habitus_raw, "Not Known"),
      iucn_status   = ifelse(!is.na(na_if(.iucn_raw, "")), .iucn_raw, "Not Assessed"),
      indo_protect  = ifelse(!is.na(na_if(.indo_protect_raw, "")), .indo_protect_raw, "Not Known"),
      cites_status  = ifelse(!is.na(na_if(.cites_raw, "")), .cites_raw, "Not Known")
    ) %>%
    filter(!is.na(observed_on))
  
  df
}

obs_raw <- load_obs_data(DATA_PATH)

# ── Zone assignment (point-in-polygon spatial join with the HPPB border) ───
# Assigns each observation to one of the three boundary polygons (Arboretum,
# HPPB, KTO) based on its coordinates, so alpha diversity can be grouped by
# zone and beta diversity can be compared between zones. Observations
# without coordinates can't be spatially joined, and observations that fall
# outside all three polygons don't match any polygon — both cases are folded
# into "HPPB" (rather than a separate "No Coordinates" / "Outside Boundary"
# bucket) so nothing is dropped from zone-based analysis.
assign_zone <- function(df, border) {
  df$zone <- "HPPB"
  if (is.null(border) || nrow(border) == 0) return(df)
  
  pts_idx <- which(df$has_coord)
  if (length(pts_idx) == 0) return(df)
  
  pts <- sf::st_as_sf(df[pts_idx, , drop = FALSE],
                      coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
  pts$.zone_row_id <- seq_len(nrow(pts))
  
  joined <- suppressWarnings(
    sf::st_join(pts, border["Nama_Lokas"], join = sf::st_within, left = TRUE)
  )
  # A point could match more than one polygon in edge cases (e.g. shared
  # borders) — keep only the first match per point so rows never duplicate.
  joined <- joined[!duplicated(joined$.zone_row_id), ]
  joined <- joined[order(joined$.zone_row_id), ]
  
  zone_vals <- as.character(sf::st_drop_geometry(joined)$Nama_Lokas)
  # Points outside all three polygons are folded into "HPPB" as well.
  zone_vals[is.na(zone_vals)] <- "HPPB"
  df$zone[pts_idx] <- zone_vals
  df
}

obs_raw <- assign_zone(obs_raw, hppb_border)
ZONE_CHOICES <- sort(unique(obs_raw$zone))

# PIN gate for the Taxon Search download (this is the observer's own data, so
# a download requires knowing the PIN first -- see dl_search_ask / dl_pin_submit
# in the server for the check).
# Set this as an environment variable (Connect Cloud: content settings >
# Variables; locally: DOWNLOAD_PIN=xxxx in a .Renviron file next to app.R) so
# the PIN is never stored in the source code. If it is not set, downloads stay
# locked rather than falling back to a PIN written in the code.
DOWNLOAD_PIN <- Sys.getenv("DOWNLOAD_PIN", unset = "")
if (!nzchar(DOWNLOAD_PIN)) {
  message("DOWNLOAD_PIN is not set: PIN-protected downloads are disabled.")
}

MIN_DATE <- min(obs_raw$observed_on, na.rm = TRUE)
MAX_DATE <- max(obs_raw$observed_on, na.rm = TRUE)
TAXON_CHOICES <- sort(unique(obs_raw$taxon_group))

# ── Helper functions ────────────────────────────────────────────────────────

# Attributes that make a KPI card clickable: opens the data view for `target`
# (see kpiOpen() in the Overview tab and the kpi_view logic in the server).
kpi_click_attrs <- function(target) {
  list(
    class     = "kpi-card kpi-clickable",
    role      = "button",
    tabindex  = "0",
    title     = "Click to see the data behind this number",
    onclick   = sprintf("kpiOpen('%s')", target),
    onkeydown = sprintf("if (event.key === 'Enter') { kpiOpen('%s'); }", target)
  )
}

kpi_card <- function(icon, value, label, border_color = light_green, note = NULL, target = NULL) {
  attrs <- if (is.null(target)) list(class = "kpi-card") else kpi_click_attrs(target)
  attrs$style <- paste0("border-left-color:", border_color, ";")
  do.call(div, c(attrs, list(
    div(class = "kpi-icon", icon),
    div(class = "kpi-value", value),
    div(class = "kpi-label", label),
    if (!is.null(note)) div(class = "value-note", note),
    if (!is.null(target)) div(class = "kpi-hint", HTML("View data &rarr;"))
  )))
}

build_matrix <- function(df, group_var) {
  # Group x species matrix used for vegan diversity analysis.
  # Only observations identified down to species level (species_id) are counted,
  # so richness/diversity reflect real species, not genus- or family-level IDs.
  # .group_key is used instead of group_var directly so that grouping by
  # "species_id" itself doesn't create a duplicate-column conflict.
  df2 <- df %>%
    filter(!is.na(species_id)) %>%
    mutate(.group_key = .data[[group_var]])
  
  tab <- df2 %>%
    count(.group_key, species_id) %>%
    pivot_wider(names_from = species_id, values_from = n, values_fill = 0)
  mat <- as.data.frame(tab)
  rownames(mat) <- as.character(mat$.group_key)
  mat$.group_key <- NULL
  mat
}

get_choices <- function(df, col) {
  vals <- unique(df[[col]])
  vals <- vals[!is.na(vals)]
  sort(vals)
}

# Renders one page of a responsive card grid for a data frame of observations,
# used by the "Grid" view toggle on the Taxon Search and Phenology tabs, plus
# a numbered pagination bar (First / 1 2 3 ... / Last) underneath. `meta_fun`
# takes one row and returns the tagList of extra detail lines shown under the
# species name. `page_input_id` is the Shiny input the pagination buttons
# write to (via Shiny.setInputValue) -- the caller listens on it with
# observeEvent() and stores the current page in a reactiveVal.
build_grid_page <- function(df, meta_fun, page, page_input_id, page_size = 24) {
  n_total <- nrow(df)
  if (n_total == 0) {
    return(tags$p(class = "value-note", "No records match the current filters."))
  }
  total_pages <- max(1L, ceiling(n_total / page_size))
  page <- if (is.null(page) || is.na(page)) 1L else max(1L, min(as.integer(page), total_pages))
  
  start_row <- (page - 1L) * page_size + 1L
  end_row   <- min(page * page_size, n_total)
  df_show   <- df %>% slice(start_row:end_row)
  
  cards <- lapply(seq_len(nrow(df_show)), function(i) {
    d <- df_show[i, ]
    img_tag <- if (isTRUE(d$has_photo) && !is.na(d$image_url) && nzchar(d$image_url)) {
      tags$img(src = d$image_url, class = "card-grid-img", loading = "lazy")
    } else {
      div(class = "card-grid-img-placeholder", "\U0001F33F")
    }
    div(class = "card-grid-item",
        img_tag,
        div(class = "card-grid-body",
            div(class = "card-grid-title", d$display_name),
            div(class = "card-grid-meta", meta_fun(d)),
            tags$a(href = d$url, target = "_blank", class = "card-grid-link", "Open \u2197")
        )
    )
  })
  
  tagList(
    div(class = "card-grid", cards),
    tags$p(class = "grid-summary",
           sprintf("Showing %s\u2013%s of %s records", scales::comma(start_row), scales::comma(end_row), scales::comma(n_total))),
    build_pagination_bar(page, total_pages, page_input_id)
  )
}

# Numbered pagination bar (First / Prev / 1 2 3 ... / Next / Last). Each
# control is a plain button whose onclick fires Shiny.setInputValue() for
# page_input_id, so no per-page server-side observer is needed -- the caller
# just listens once on that one input id.
build_pagination_bar <- function(current, total_pages, page_input_id) {
  if (total_pages <= 1) return(NULL)
  
  go <- function(target) sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", page_input_id, target)
  
  nav_btn <- function(label, target, disabled) {
    tags$button(type = "button",
                class = paste(c("grid-page-btn", "grid-page-nav", if (disabled) "disabled"), collapse = " "),
                disabled = if (disabled) "disabled" else NULL,
                onclick = if (!disabled) go(target) else NULL,
                label)
  }
  num_btn <- function(p) {
    tags$button(type = "button",
                class = paste(c("grid-page-btn", if (p == current) "active"), collapse = " "),
                onclick = if (p != current) go(p) else NULL,
                as.character(p))
  }
  
  # Always show first/last plus a small window around the current page;
  # collapse any gaps into an ellipsis, DT/pagination-style.
  window_pages <- unique(sort(c(1L, total_pages, seq(max(1L, current - 2L), min(total_pages, current + 2L)))))
  items <- list()
  prev_p <- 0L
  for (p in window_pages) {
    if (p - prev_p > 1L) items <- c(items, list(tags$span(class = "grid-page-ellipsis", "\u2026")))
    items <- c(items, list(num_btn(p)))
    prev_p <- p
  }
  
  div(class = "grid-pagination",
      nav_btn("\u00ab First", 1L, current == 1L),
      nav_btn("\u2039 Prev", max(1L, current - 1L), current == 1L),
      items,
      nav_btn("Next \u203a", min(total_pages, current + 1L), current == total_pages),
      nav_btn("Last \u00bb", total_pages, current == total_pages)
  )
}

diversity_table <- function(mat) {
  richness <- specnumber(mat)
  shannon  <- diversity(mat, index = "shannon")
  simpson  <- diversity(mat, index = "simpson")
  evenness <- ifelse(richness > 1, shannon / log(richness), 0)
  n_obs    <- rowSums(mat)
  tibble(
    Group         = rownames(mat),
    Observations  = n_obs,
    Richness      = richness,
    Shannon       = round(shannon, 3),
    Simpson       = round(simpson, 3),
    Evenness      = round(evenness, 3)
  ) %>% arrange(desc(Observations))
}

# ==============================================================================
# UI
# ==============================================================================

ui <- page_navbar(
  title = tags$span(
    tags$span("\U0001F33F", class = "me-1"),
    "HPPB Biodiversity"
  ),
  theme   = hppb_theme,
  bg      = forest_green,
  inverse = TRUE,
  header  = tags$head(
    tags$title("HPPB Biodiversity Dashboard"),
    tags$style(HTML("
      /* Compact 2-column Taxon Group legend so it stays short and never
         overlaps the cards/buttons above the map. Rows/title are wrapped
         into .legend-row / .legend-title by the onRender JS in make_map(). */
      .leaflet-control.info.legend.legend-compact {
        max-width: 260px;
        max-height: 260px;
        overflow-y: auto;
        padding: 5px 8px;
      }
      .leaflet-control.info.legend.legend-compact .legend-title {
        font-weight: 600;
        font-size: 11px;
        line-height: 1.2;
        margin-bottom: 3px;
      }
      .leaflet-control.info.legend.legend-compact .legend-grid {
        column-count: 1;
        column-gap: 8px;
      }
      .leaflet-control.info.legend.legend-compact .legend-row {
        break-inside: avoid;
        white-space: normal;
        overflow-wrap: break-word;
        font-size: 10px;
        line-height: 1.35;
      }
      .leaflet-control.info.legend.legend-compact .legend-row i {
        width: 9px;
        height: 9px;
        margin-right: 3px;
        vertical-align: middle;
      }
      /* Wide screens have room for the legend to spread into 2 columns
         without clipping any label; on narrower screens it stays a single,
         scrollable column instead so nothing gets cut off or overlapped. */
      @media (min-width: 992px) {
        .leaflet-control.info.legend.legend-compact {
          max-width: 320px;
        }
        .leaflet-control.info.legend.legend-compact .legend-grid {
          column-count: 2;
        }
      }

      /* Layers control: collapsed to a small icon by default; expands on
         hover/click (Leaflet's built-in behaviour) instead of sitting open
         above the map permanently. */
      .leaflet-control-layers {
        font-size: 12px;
      }
    "))
  ),
  
  # ── Global filters (visible on every tab via the sidebar) ───────────────
  sidebar = sidebar(
    width = 300,
    title = "\U0001F50D Filters",
    dateRangeInput("f_date", "Date Range",
                   start = MIN_DATE, end = MAX_DATE,
                   min = MIN_DATE, max = MAX_DATE,
                   separator = " to "),
    checkboxGroupInput("f_taxon", "Taxon Group",
                       choices  = setNames(TAXON_CHOICES,
                                           ifelse(TAXON_CHOICES %in% names(taxon_labels),
                                                  taxon_labels[TAXON_CHOICES], TAXON_CHOICES)),
                       selected = TAXON_CHOICES),
    checkboxGroupInput("f_grade", "Quality Grade",
                       choices  = unique(obs_raw$grade_label),
                       selected = unique(obs_raw$grade_label)),
    checkboxInput("f_exclude_captive", "Exclude captive / cultivated records", value = FALSE),
    textInput("f_search", "Search species / common name", placeholder = "e.g. Polypedates"),
    actionButton("f_reset", "\u21BB Reset Filters", class = "btn-outline-secondary w-100"),
    hr(),
    actionButton("dl_filtered_ask", "\U0001F512 Download Filtered Data (.csv)", class = "btn-primary w-100")
  ),
  
  # ── Tab 1: Overview ───────────────────────────────────────────────────────
  nav_panel(
    title = "\U0001F3E0 Overview",
    tags$style(HTML("
      .kpi-clickable { cursor: pointer; }
      .kpi-clickable:focus-visible { outline: 3px solid #D4A017; outline-offset: 2px; }
      .kpi-hint { position: absolute; right: 0.9rem; bottom: 0.5rem; font-size: 0.68rem;
                  font-weight: 600; color: #52B788; opacity: 0; transition: opacity 0.2s; }
      .kpi-clickable:hover .kpi-hint, .kpi-clickable:focus-visible .kpi-hint { opacity: 1; }
    ")),
    tags$script(HTML("
      // Open the data view for a KPI card. A history entry is pushed so the
      // browser's Back button returns to the Overview, same as the in-app button.
      window.kpiOpen = function(key) {
        var st = { kpi: key };
        if (history.state && history.state.kpi) { history.replaceState(st, '', '#data-' + key); }
        else { history.pushState(st, '', '#data-' + key); }
        Shiny.setInputValue('kpi_open', key, { priority: 'event' });
        window.scrollTo(0, 0);
      };
      window.kpiBack = function() {
        if (history.state && history.state.kpi) { history.back(); }
        else { Shiny.setInputValue('kpi_open', '', { priority: 'event' }); }
      };
      window.addEventListener('popstate', function(e) {
        var key = (e.state && e.state.kpi) ? e.state.kpi : '';
        Shiny.setInputValue('kpi_open', key, { priority: 'event' });
      });
    ")),
    uiOutput("kpi_row"),
    br(),
    conditionalPanel(
      condition = "!output.kpi_data_open",
    fluidRow(
      column(7,
             card(
               card_header("\U0001F5FA\uFE0F Observation Locations"),
               card_body(padding = 0, leafletOutput("map_overview", height = "400px"))
             )
      ),
      column(5,
             card(
               card_header("\U0001F9EC Taxon Group Composition"),
               card_body(
                 plotlyOutput("taxon_sunburst", height = "400px"),
                 tags$p(class = "value-note mt-1",
                        "Click a segment to zoom in from Taxon Group \u2192 Family \u2192 Species (species ",
                        "level only shows for observations identified down to species); click the center ",
                        "to zoom back out.")
               )
             )
      )
    ),
    fluidRow(
      column(6,
             card(
               card_header("\U0001F41B Top 15 Most Observed Species"),
               card_body(plotlyOutput("top_species_bar", height = "360px"))
             )
      ),
      column(6,
             card(
               card_header("\U0001F4C8 Monthly Observation Trend"),
               card_body(plotlyOutput("monthly_trend", height = "360px"))
             )
      )
    )
    ),
    
    # Data view opened by clicking a KPI card above (replaces the charts until
    # "Back" is pressed)
    conditionalPanel(
      condition = "output.kpi_data_open",
      card(
        card_header(
          div(style = "display:flex; justify-content:space-between; align-items:center; width:100%;",
              uiOutput("kpi_data_title", inline = TRUE),
              tags$button(type = "button", class = "btn btn-outline-success btn-sm",
                          onclick = "kpiBack()", HTML("&larr; Back to Overview")))
        ),
        card_body(
          uiOutput("kpi_data_note"),
          DTOutput("kpi_table")
        )
      )
    )
  ),
  
  # ── Tab 3: Diversity ──────────────────────────────────────────────────────
  nav_panel(
    title = "\U0001F9EC Diversity",
    div(class = "section-header", "\U0001F52C Biodiversity Indices"),
    div(class = "filter-panel",
        fluidRow(
          column(3, selectizeInput("dv_kingdom", "Kingdom", choices = NULL)),
          column(3, selectizeInput("dv_phylum",  "Phylum",  choices = NULL)),
          column(3, selectizeInput("dv_class",   "Class",   choices = NULL)),
          column(3, selectizeInput("dv_order",   "Order",   choices = NULL))
        ),
        fluidRow(
          column(3, selectizeInput("dv_family",  "Family",  choices = NULL)),
          column(3, selectizeInput("dv_genus",   "Genus",   choices = NULL)),
          column(3, selectizeInput("dv_species", "Species", choices = NULL)),
          column(3, selectizeInput("dv_year",    "Year",    choices = NULL))
        ),
        fluidRow(
          column(3, selectizeInput("dv_zone", "Zone", choices = NULL)),
          column(3, style = "display:flex; align-items:flex-end;",
                 actionButton("dv_reset", "\u21BB Reset Taxon Filters", class = "btn-outline-secondary w-100"))
        ),
        tags$p(class = "value-note mb-0 mt-1",
               "Narrow the whole Diversity tab down to a specific taxon, year, or zone \u2014 e.g. Kingdom = Plantae ",
               "and Zone = Arboretum shows diversity indices for plants in that zone only. This combines with the ",
               "global sidebar filters. The Zone filter here is ignored by the Beta Diversity section below, since ",
               "that section's whole purpose is to compare zones against each other.")
    ),
    fluidRow(
      column(4,
             div(class = "filter-panel",
                 selectInput("div_group", "Group by",
                             choices = c("Taxon Group" = "taxon_group",
                                         "Family"      = "family",
                                         "Order"       = "order_nm",
                                         "Month"       = "mo_label",
                                         "Zone (HPPB/Arboretum/KTO)" = "zone",
                                         "Species"     = "species_id"),
                             selected = "taxon_group"),
                 tags$p(class = "value-note",
                        "Shannon & Simpson indices are computed from a group \u00d7 species matrix on the currently filtered data. ",
                        "Shannon typically ranges 0\u20135 (higher = more diverse); Evenness (0\u20131) reflects how evenly abundance is spread across species. ",
                        "Grouping by \u201cSpecies\u201d shows raw observation counts per species instead \u2014 richness and diversity are trivially 1 and 0 at that resolution, by definition.")
             )
      ),
      column(8,
             card(
               card_header("\U0001F4CA Richness & Diversity by Group"),
               card_body(plotlyOutput("diversity_bar", height = "340px"))
             )
      )
    ),
    fluidRow(
      column(12,
             card(
               card_header("\U0001F4CB Diversity Index Table"),
               card_body(DTOutput("diversity_table"))
             )
      )
    ),
    fluidRow(
      column(6,
             card(
               card_header("\U0001F4C9 Rank-Abundance Curve (Species Dominance)"),
               card_body(plotlyOutput("rank_abundance", height = "340px"))
             )
      ),
      column(6,
             card(
               card_header("\U0001F331 Species Accumulation Curve (Cumulative by Month)"),
               card_body(plotlyOutput("accumulation_curve", height = "340px"))
             )
      )
    ),
    div(class = "section-header mt-4", "\U0001F30D Beta Diversity Between Zones"),
    fluidRow(
      column(12,
             tags$p(class = "value-note mb-3",
                    "Beta diversity compares species composition between the three boundary zones (Arboretum, HPPB, KTO) ",
                    "using Bray\u2013Curtis dissimilarity on the currently filtered data. 0 = identical species composition; ",
                    "1 = no species in common. Only observations identified to species level are included. Observations ",
                    "without coordinates, or that fall outside all three polygons, are grouped into the HPPB zone rather ",
                    "than excluded, so they still count toward that zone's diversity.")
      )
    ),
    fluidRow(
      column(6,
             card(
               card_header("\U0001F525 Pairwise Dissimilarity Heatmap"),
               card_body(plotlyOutput("beta_heatmap", height = "340px"))
             )
      ),
      column(6,
             card(
               card_header("\U0001F4CB Pairwise Dissimilarity Table"),
               card_body(DTOutput("beta_table"))
             )
      )
    )
  ),
  
  # ── Tab 4: Taxonomy ───────────────────────────────────────────────────────
  nav_panel(
    title = "\U0001F333 Taxonomy",
    div(class = "section-header", "\U0001F9EA Taxonomic Structure of Observations"),
    fluidRow(
      column(7,
             card(
               card_header("Hierarchy Map: Order \u2192 Family \u2192 Species"),
               card_body(
                 plotlyOutput("taxonomy_treemap", height = "460px"),
                 tags$p(class = "value-note mt-1", "Click any block to zoom into that order or family, down to individual species \u2014 the table on the right updates to match what you've clicked.")
               )
             )
      ),
      column(5,
             card(
               card_header(uiOutput("taxo_table_header")),
               card_body(DTOutput("family_table"))
             )
      )
    ),
    br(),
    fluidRow(
      column(7,
             card(
               card_header("\U0001F4CA Observations vs. Species Richness by Order"),
               card_body(
                 plotlyOutput("taxo_obs_species_bar", height = "380px"),
                 tags$p(class = "value-note mt-1",
                        "Top 15 orders (within the current filters), comparing the number of ",
                        "observations against the number of distinct species recorded.")
               )
             )
      ),
      column(5,
             card(
               card_header("\U0001F50D Select Taxon for Detail"),
               card_body(
                 selectizeInput("taxo_pick_order", "Order", choices = NULL, width = "100%"),
                 uiOutput("taxo_pick_summary")
               )
             )
      )
    ),
    br(),
    div(class = "section-header", "\U0001F52C Explore by Taxonomic Rank (Kingdom \u2192 Species)"),
    tags$p(class = "value-note mb-2",
           "Drill down the full taxonomic hierarchy, from Kingdom all the way to Species. Leave a field ",
           "on \u201cAll\u201d to stop at that level \u2014 the panel below then shows the number of observations, ",
           "their percentage of the current filtered dataset, and the list of species involved. This ",
           "combines with the global sidebar filters (date, taxon group, grade, etc.)."),
    div(class = "filter-panel",
        fluidRow(
          column(3, selectizeInput("tx_kingdom", "Kingdom", choices = NULL)),
          column(3, selectizeInput("tx_phylum",  "Phylum",  choices = NULL)),
          column(3, selectizeInput("tx_class",   "Class",   choices = NULL)),
          column(3, selectizeInput("tx_order",   "Order",   choices = NULL))
        ),
        fluidRow(
          column(3, selectizeInput("tx_family",  "Family",  choices = NULL)),
          column(3, selectizeInput("tx_genus",   "Genus",   choices = NULL)),
          column(3, selectizeInput("tx_species", "Species", choices = NULL)),
          column(3, style = "display:flex; align-items:flex-end;",
                 actionButton("tx_reset", "\u21BB Reset", class = "btn-outline-secondary w-100"))
        )
    ),
    fluidRow(
      column(12,
             card(
               card_header("\U0001F4CA Summary for Selected Taxon"),
               card_body(uiOutput("tx_taxon_summary"))
             )
      )
    )
  ),
  
  # ── Tab 4b: Habitus & Conservation Status ───────────────────────────────────
  nav_panel(
    title = "\U0001F343 Habitus & Conservation",
    div(class = "section-header", "\U0001F50D Taxonomic Filter (Kingdom \u2192 Family) & Zone"),
    div(class = "filter-panel",
        tags$p(class = "value-note mt-0 mb-2",
               "Narrow every chart and the map on this tab down to a specific taxonomic group and/or ",
               "Zone (Arboretum / HPPB / KTO). Leave a field on \u201cAll\u201d to ignore it. These filters ",
               "combine with the global sidebar filters (date, taxon group, grade, etc.)."),
        fluidRow(
          column(3, selectizeInput("st_kingdom", "Kingdom", choices = NULL)),
          column(3, selectizeInput("st_phylum",  "Phylum",  choices = NULL)),
          column(3, selectizeInput("st_class",   "Class",   choices = NULL)),
          column(3, selectizeInput("st_order",   "Order",   choices = NULL))
        ),
        fluidRow(
          column(3, selectizeInput("st_family",  "Family",  choices = NULL)),
          column(3, selectizeInput("st_zone",    "Zone",    choices = NULL)),
          column(3, style = "display:flex; align-items:flex-end;",
                 actionButton("st_reset", "\u21BB Reset Taxonomic Filter", class = "btn-outline-secondary w-100"))
        )
    ),
    div(class = "section-header", "\U0001F5FA\uFE0F Where & With What Status"),
    fluidRow(
      column(3,
             div(class = "filter-panel",
                 selectInput("status_map_var", "Color map by",
                             choices = c("Habitus (Plant Growth Form)"    = "habitus",
                                         "IUCN Red List Status"           = "iucn_status",
                                         "CITES Appendix"                 = "cites_status",
                                         "Indonesian Protection Status"   = "indo_protect"),
                             selected = "habitus"),
                 tags$p(class = "value-note",
                        "Switch the field above to change which status colours/filters the map \u2014 e.g. keep ",
                        "\u201cHabitus\u201d and, once picked, use the Habitus dropdown further down this tab to ",
                        "narrow the map to just \u201cTree\u201d records; switch to \u201cIUCN Red List Status\u201d and ",
                        "use its dropdown to show only \u201cLC\u201d points, and so on. The map always follows ",
                        "whichever field is selected here plus that field's own \u201cSelect \u2026 for Detail\u201d ",
                        "dropdown below \u2014 leave that dropdown on \u201cAll\u201d to see every category at once.")
             )
      ),
      column(9,
             card(
               card_header("\U0001F5FA\uFE0F Observation Locations by Status"),
               card_body(padding = 0, leafletOutput("status_map", height = "440px")),
               card_footer(class = "value-note", textOutput("status_map_note", inline = TRUE))
             )
      )
    ),
    br(),
    div(class = "section-header", "\U0001F33F Plant Growth Habitus"),
    tags$p(class = "value-note mb-3",
           "Based on the iNaturalist observation field \u201cplant growth habitus\u201d, which is optional ",
           "and only filled in for a small subset of plant observations \u2014 most records will fall into ",
           "the \u201cNot Yet Known\u201d category until this field is more widely completed on iNaturalist."),
    fluidRow(
      column(5,
             card(
               card_header("\U0001F4CA Habitus Distribution"),
               card_body(plotlyOutput("habitus_donut", height = "420px"))
             )
      ),
      column(7,
             card(
               card_header("\U0001F50D Select Habitus for Detail"),
               card_body(
                 selectizeInput("habitus_pick", "Habitus", choices = NULL, width = "100%"),
                 uiOutput("habitus_summary")
               )
             )
      )
    ),
    br(),
    div(class = "section-header", "\U0001F6E1\uFE0F Conservation Status (IUCN Red List)"),
    tags$p(class = "value-note mb-3",
           "Based on the iNaturalist observation field \u201ciucn redlist\u201d. This field is also optional ",
           "and not yet widely filled in, so most observations will fall into the \u201cNot Yet Assessed\u201d ",
           "category \u2014 this doesn't mean the species is safe, only that its IUCN status hasn't been ",
           "recorded in this dataset."),
    fluidRow(
      column(5,
             card(
               card_header("\U0001F4CA IUCN Status Distribution"),
               card_body(plotlyOutput("iucn_donut", height = "420px"))
             )
      ),
      column(7,
             card(
               card_header("\U0001F50D Select IUCN Status for Detail"),
               card_body(
                 selectizeInput("iucn_pick", "IUCN Red List Status", choices = NULL, width = "100%"),
                 uiOutput("iucn_summary")
               )
             )
      )
    ),
    br(),
    div(class = "section-header", "\U0001F4DC CITES Appendix"),
    tags$p(class = "value-note mb-3",
           "Based on the iNaturalist observation field \u201ccites appendix\u201d (Appendix I/II/III or ",
           "\u201cNot Listed\u201d). This field is optional and not yet widely filled in, so most ",
           "observations will fall into the \u201cNot Yet Known\u201d category."),
    fluidRow(
      column(5,
             card(
               card_header("\U0001F4CA CITES Appendix Distribution"),
               card_body(plotlyOutput("cites_donut", height = "420px"))
             )
      ),
      column(7,
             card(
               card_header("\U0001F50D Select CITES Appendix for Detail"),
               card_body(
                 selectizeInput("cites_pick", "CITES Appendix", choices = NULL, width = "100%"),
                 uiOutput("cites_summary")
               )
             )
      )
    ),
    br(),
    div(class = "section-header", "\U0001F1EE\U0001F1E9 Indonesian Protection Status"),
    tags$p(class = "value-note mb-3",
           "Based on the iNaturalist observation field \u201cindonesian protection status\u201d (e.g. protected ",
           "under Permen LHK/PP RI regulations, or \u201cNot Protected\u201d). This field is optional and not ",
           "yet widely filled in, so most observations will fall into the \u201cNot Yet Known\u201d category."),
    fluidRow(
      column(5,
             card(
               card_header("\U0001F4CA Indonesian Protection Status Distribution"),
               card_body(plotlyOutput("indo_donut", height = "420px"))
             )
      ),
      column(7,
             card(
               card_header("\U0001F50D Select Protection Status for Detail"),
               card_body(
                 selectizeInput("indo_pick", "Indonesian Protection Status", choices = NULL, width = "100%"),
                 uiOutput("indo_summary")
               )
             )
      )
    )
  ),
  
  # ── Tab 5: Trends ─────────────────────────────────────────────────────────
  nav_panel(
    title = "\U0001F4C8 Trends",
    div(class = "section-header", "\U0001F4C5 Temporal Observation Patterns"),
    div(class = "filter-panel",
        fluidRow(
          column(3, selectizeInput("trend_zone", "Zone", choices = c("All", ZONE_CHOICES), selected = "All")),
          column(9, style = "display:flex; align-items:flex-end;",
                 tags$p(class = "value-note mb-2",
                        "Filter the charts below by Zone (Arboretum / HPPB / KTO). This combines with the ",
                        "global sidebar filters (date, taxon group, grade, etc.)."))
        )
    ),
    fluidRow(
      column(6,
             card(
               card_header("Observations per Year"),
               card_body(plotlyOutput("yearly_bar", height = "320px"))
             )
      ),
      column(6,
             card(
               card_header("Seasonal Pattern (Average by Month, All Years)"),
               card_body(plotlyOutput("seasonality_bar", height = "320px"))
             )
      )
    ),
    fluidRow(
      column(6,
             card(
               card_header("Activity by Day of Week"),
               card_body(plotlyOutput("weekday_bar", height = "320px"))
             )
      ),
      column(6,
             card(
               card_header("Cumulative Observations Over Time"),
               card_body(plotlyOutput("cumulative_area", height = "320px"))
             )
      )
    )
  ),
  
  # ── Tab 6: Contributors ───────────────────────────────────────────────────
  nav_panel(
    title = "\U0001F465 Contributors",
    div(class = "section-header", "\U0001F9D1\u200D\U0001F4BB Contributors & Data Quality"),
    fluidRow(
      column(7,
             card(
               card_header("Top 15 Contributors"),
               card_body(plotlyOutput("contributor_bar", height = "420px"))
             )
      ),
      column(5,
             card(
               card_header("Quality Grade Distribution"),
               card_body(plotlyOutput("grade_donut", height = "420px"))
             )
      )
    ),
    fluidRow(
      column(12,
             card(
               card_header("Summary by Contributor"),
               card_body(DTOutput("contributor_table"))
             )
      )
    )
  ),
  
  # ── Tab 7: Taxon Search & Download ────────────────────────────────────────
  nav_panel(
    title = "\U0001F50E Taxon Search",
    div(class = "section-header", "\U0001F50E Search by Taxonomic Rank & Download Results"),
    div(class = "filter-panel",
        tags$p(class = "value-note mt-0 mb-2",
               "Search across the full taxonomic hierarchy, from Kingdom down to Species, and/or by ",
               "Zone (Arboretum / HPPB / KTO). Leave a field on \u201cAll\u201d to ignore it. These filters ",
               "combine with the global sidebar filters (date, taxon group, grade, etc.)."),
        fluidRow(
          column(3, selectizeInput("s_kingdom", "Kingdom", choices = NULL)),
          column(3, selectizeInput("s_phylum",  "Phylum",  choices = NULL)),
          column(3, selectizeInput("s_class",   "Class",   choices = NULL)),
          column(3, selectizeInput("s_order",   "Order",   choices = NULL))
        ),
        fluidRow(
          column(3, selectizeInput("s_family",  "Family",  choices = NULL)),
          column(3, selectizeInput("s_genus",   "Genus",   choices = NULL)),
          column(3, selectizeInput("s_species", "Species", choices = NULL)),
          column(3, selectizeInput("s_zone",    "Zone",    choices = NULL))
        ),
        fluidRow(
          column(3, style = "display:flex; align-items:flex-end;",
                 actionButton("s_reset", "\u21BB Reset Search", class = "btn-outline-secondary w-100"))
        )
    ),
    fluidRow(
      column(7,
             card(
               card_header("\U0001F5FA\uFE0F Locations of Matching Observations"),
               card_body(padding = 0, leafletOutput("search_map", height = "420px")),
               card_footer(class = "value-note", textOutput("search_map_note", inline = TRUE))
             )
      ),
      column(5,
             card(
               card_header("\U0001F98B Species Found in This Search"),
               card_body(
                 tags$p(class = "value-note mt-0 mb-2",
                        "Species-level identifications among the current search results, most-observed first. ",
                        "Pick a Zone above to see which species have been recorded there."),
                 uiOutput("search_species_list")
               )
             )
      )
    ),
    fluidRow(
      column(12,
             card(
               card_header(
                 div(style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:0.6rem;",
                     textOutput("search_count", inline = TRUE),
                     div(style = "display:flex; align-items:center; gap:0.8rem;",
                         radioButtons("search_view", NULL, inline = TRUE,
                                      choices = c("\U0001F4CB Daftar" = "list", "\U0001F5BC\uFE0F Grid" = "grid"),
                                      selected = "list"),
                         actionButton("dl_search_ask", "\U0001F512 Download Search Results (.csv)", class = "btn-primary")
                     )
                 )
               ),
               card_body(
                 conditionalPanel(condition = "input.search_view == 'list'", DTOutput("search_table")),
                 conditionalPanel(condition = "input.search_view == 'grid'", uiOutput("search_grid"))
               )
             )
      )
    )
  ),
  
  # ── Tab 8: Phenology & Traits ────────────────────────────────────────────
  nav_panel(
    title = "\U0001F33A Phenology",
    div(class = "section-header", "\U0001F33A Phenology & Life-History Traits"),
    tags$p(class = "value-note mb-3",
           "Based on iNaturalist observation fields (fern/flowering phenology, phenology cycle, ",
           "seed behavior, sex). ",
           "These fields are optional and only filled in for a subset of observations, so the ",
           "numbers below are naturally much smaller than the full dataset."),
    div(class = "filter-panel",
        fluidRow(
          column(4, selectizeInput("p_phylum", "Phylum", choices = NULL)),
          column(4, selectizeInput("p_class",  "Class",  choices = NULL)),
          column(4, selectizeInput("p_order",  "Order",  choices = NULL))
        ),
        fluidRow(
          column(4, selectizeInput("p_family",  "Family",  choices = NULL)),
          column(4, selectizeInput("p_genus",   "Genus",   choices = NULL)),
          column(4, selectizeInput("p_species", "Species", choices = NULL))
        ),
        fluidRow(
          column(3, selectizeInput("p_month", "Month", choices = NULL)),
          column(3, selectizeInput("p_year",  "Year",  choices = NULL)),
          column(3, selectizeInput("p_seed",  "Seed Behavior", choices = NULL)),
          column(3, selectizeInput("p_zone",  "Zone",  choices = c("All", ZONE_CHOICES), selected = "All"))
        ),
        fluidRow(
          column(3, style = "display:flex; align-items:flex-end;",
                 actionButton("p_reset", "\u21BB Reset Phenology Filters", class = "btn-outline-secondary w-100"))
        )
    ),
    uiOutput("pheno_kpi_row"),
    br(),
    fluidRow(
      column(12,
             card(
               card_header("\U0001F5FA\uFE0F Distribution Map (filtered by taxon / date above)"),
               card_body(padding = 0, leafletOutput("pheno_map", height = "400px")),
               card_footer(class = "value-note", textOutput("pheno_map_note", inline = TRUE))
             )
      )
    ),
    br(),
    fluidRow(
      column(4,
             card(
               card_header("Flowering Phenology Cycle"),
               card_body(plotlyOutput("pheno_cycle_bar", height = "300px"))
             )
      ),
      column(4,
             card(
               card_header("Flowering Phenology (Flower / Fruit)"),
               card_body(plotlyOutput("pheno_flowering_bar", height = "300px"))
             )
      ),
      column(4,
             card(
               card_header("Seed Behavior"),
               card_body(plotlyOutput("pheno_seed_bar", height = "300px"))
             )
      )
    ),
    fluidRow(
      column(12,
             card(
               card_header("\U0001F4C5 Monthly Pattern per Phenology Phase (Peak Season)"),
               card_body(
                 plotlyOutput("pheno_monthly_heatmap", height = "360px"),
                 tags$p(class = "value-note mt-2 mb-2",
                        "Darker cells = more observations recorded in that month for that phenology ",
                        "phase (flowering phenology cycle) \u2014 use this to spot which month each ",
                        "phase peaks in."),
                 uiOutput("pheno_peak_summary")
               )
             )
      )
    ),
    fluidRow(
      column(12,
             card(
               card_header(
                 div(style = "display:flex; justify-content:space-between; align-items:center;",
                     "\U0001F4CB Records with Phenology / Trait Data",
                     div(style = "display:flex; align-items:center; gap:0.8rem;",
                         radioButtons("pheno_view", NULL, inline = TRUE,
                                      choices = c("\U0001F4CB Daftar" = "list", "\U0001F5BC\uFE0F Grid" = "grid"),
                                      selected = "list"),
                         actionButton("dl_pheno_ask", "\U0001F512 Download These Records (.csv)", class = "btn-primary")
                     )
                 )
               ),
               card_body(
                 conditionalPanel(condition = "input.pheno_view == 'list'", DTOutput("pheno_table")),
                 conditionalPanel(condition = "input.pheno_view == 'grid'", uiOutput("pheno_grid"))
               )
             )
      )
    )
  ),
  
  # ── Tab 9: About ──────────────────────────────────────────────────────────
  nav_panel(
    title = "\u2139\uFE0F About",
    div(class = "section-header", "\u2139\uFE0F About HPPB, Kebun Raya Unand & This Dashboard"),
    fluidRow(
      column(7,
             card(
               card_header("\U0001F33F The Biological Education & Research Forest (HPPB)"),
               card_body(
                 tags$p("The Hutan Pendidikan dan Penelitian Biologi (HPPB) \u2014 the Biological Education ",
                        "and Research Forest \u2014 is a conservation forest at the Limau Manis campus of ",
                        "Universitas Andalas (Unand) in Padang, West Sumatra, managed by the Biology ",
                        "Department, Faculty of Mathematics and Natural Sciences (FMIPA). It borders the ",
                        "Bukit Barisan forest and has served as a field site for teaching, research, and ",
                        "student fieldwork for decades."),
                 tags$p("Botanical surveys around HPPB have estimated roughly 530 tree species, with ",
                        "Euphorbiaceae, Moraceae, Fagaceae, and Lauraceae as the dominant families, ",
                        "alongside 25 epiphytic fern species, 34 wild orchid species, and 21 species from ",
                        "the ginger family (Zingiberaceae) documented through research affiliated with the ",
                        "Universitas Andalas Herbarium (ANDA). The forest is also home to Sumatran primates ",
                        "such as the black-crested Sumatran langur / simpai (", tags$em("Presbytis melalophos"), "), silvery ",
                        "lutung (", tags$em("Trachypithecus cristatus"), "), long-tailed macaque (", tags$em("Macaca fascicularis"), "), and ",
                        "pig-tailed macaque (", tags$em("Macaca nemestrina"), ")."),
                 tags$p("HPPB was reorganized in 2003\u20132004 under a national Sumatran Plant Conservation ",
                        "grant, which established Kebun Raya Universitas Andalas (the Andalas University ",
                        "Botanical Garden) as an umbrella unit encompassing HPPB, an Arboretum, and a ",
                        "medicinal plant garden (Kebun Tanaman Obat). The forest underwent a further ",
                        "rehabilitation in 2017 \u2014 including boundary demarcation and species ",
                        "inventorying \u2014 to strengthen its role in Unand's \u201cGreen University\u201d ",
                        "conservation efforts."),
                 tags$p(class = "value-note mb-0",
                        "Observations shown in this dashboard were collected through the iNaturalist project ",
                        tags$a(href = "https://www.inaturalist.org/projects/kebun-raya-universitas-andalas",
                               target = "_blank", "Kebun Raya Universitas Andalas"), ".")
               )
             )
      ),
      column(5,
             card(
               card_header("\U0001F4CA About This Dashboard"),
               card_body(
                 tags$p("This dashboard visualizes biodiversity observation records for HPPB / Kebun Raya ",
                        "Unand exported from ", tags$a(href = "https://www.inaturalist.org", target = "_blank", "iNaturalist"),
                        ", a global citizen-science platform for recording and identifying wildlife ",
                        "observations."),
                 tags$p(tags$strong(paste0(scales::comma(nrow(obs_raw)), " observations")), " of ",
                        tags$strong(paste0(scales::comma(n_distinct(obs_raw$species_id[!is.na(obs_raw$species_id)])), " species")), " across ",
                        tags$strong(paste0(scales::comma(n_distinct(obs_raw$family[obs_raw$family != "Unknown"])), " families")),
                        ", spanning ", tags$strong(paste0(format(MIN_DATE, "%B %Y"), " \u2013 ", format(MAX_DATE, "%B %Y"))),
                        ", as of the current data export. These totals reflect the full dataset; ",
                        "figures on the Overview tab and elsewhere will update to match whatever ",
                        "sidebar filters are currently applied there."),
                 tags$p("Each observation includes a photo, date, location, taxonomic identification, ",
                        "observer, and a community-assigned quality grade (Research Grade, Needs ID, or ",
                        "Casual). Explore the tabs above to browse the map, biodiversity indices, ",
                        "taxonomy, trends, contributors, phenology, and the full searchable dataset.")
               )
             )
      )
    ),
    fluidRow(
      column(12,
             card(
               card_header("\U0001F4DA How to Cite"),
               card_body(
                 tags$p("If you use this dashboard or the underlying data in a publication, report, or ",
                        "presentation, please cite the following:"),
                 tags$p(tags$strong("Dataset (Zenodo):")),
                 tags$div(class = "value-note", style = "background:#F5F0E8; padding:0.8rem 1rem; border-radius:8px; font-family: monospace;",
                          "Alponsin, Mursyid, A., Nurainas, Rizaldi, Taufiq, A., Herwina, H., Adrian, S. P., ",
                          "Janra, M. N., Novarino, W.,Yasra, F., Febrimansyah, T. A & Zulaspita, W. (2026). HPPB\u2013Andalas University Botanical Garden ",
                          "Biodiversity Dataset, West Sumatra, Indonesia [Dataset]. Zenodo. ",
                          tags$a(href = "https://doi.org/10.5281/zenodo.21880773", target = "_blank",
                                 "https://doi.org/10.5281/zenodo.21880773")),
                 tags$p(class = "mt-2",
                        "Observations were collected via the iNaturalist project ",
                        tags$a(href = "https://www.inaturalist.org/projects/kebun-raya-universitas-andalas",
                               target = "_blank", "Kebun Raya Universitas Andalas"),
                        ". Individual observations remain the intellectual property of their original ",
                        "observers and photographers on iNaturalist, each under the license shown on that ",
                        "observation (this dataset includes CC-BY-NC-SA, CC-BY-NC, CC-BY, and CC-BY-NC-ND ",
                        "licensed records) \u2014 please credit the observer by name when reproducing a ",
                        "specific photo or record."),
                 tags$p(tags$strong("Background on the HPPB site:")),
                 tags$div(class = "value-note", style = "background:#F5F0E8; padding:0.8rem 1rem; border-radius:8px; font-family: monospace;",
                          "Rizaldi, Novarino, W., Nurainas, Idris, M., Nurdin, J., & Mairawita. (2018). ",
                          "An Introduction to the Biological Education and Research Forest of Andalas ",
                          "University. Universitas Andalas Press.")
               )
             )
      )
    )
  )
)

# ==============================================================================
# SERVER
# ==============================================================================

server <- function(input, output, session) {
  
  # Surface any boundary-shapefile loading problem as an in-app notification
  # (instead of a console message the user might not see) as soon as a
  # session starts.
  if (!is.null(border_load_msg)) {
    showNotification(border_load_msg, type = "warning", duration = 15)
  }
  for (m in line_load_msgs) {
    showNotification(m, type = "warning", duration = 15)
  }
  
  observeEvent(input$f_reset, {
    updateDateRangeInput(session, "f_date", start = MIN_DATE, end = MAX_DATE)
    updateCheckboxGroupInput(session, "f_taxon", selected = TAXON_CHOICES)
    updateCheckboxGroupInput(session, "f_grade", selected = unique(obs_raw$grade_label))
    updateCheckboxInput(session, "f_exclude_captive", value = FALSE)
    updateTextInput(session, "f_search", value = "")
  })
  
  # ── Taxon Search tab: cascading Kingdom \u2192 Species dropdowns ────────────
  # Each level's choices depend on every ancestor level above it, so the list
  # narrows down as the user picks a Kingdom, then Phylum, then Class, etc.
  observe({
    updateSelectizeInput(session, "s_kingdom",
                         choices = c("All", get_choices(obs_raw, "kingdom_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$s_kingdom) && input$s_kingdom != "All") df <- df %>% filter(kingdom_nm == input$s_kingdom)
    updateSelectizeInput(session, "s_phylum", choices = c("All", get_choices(df, "phylum_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$s_kingdom) && input$s_kingdom != "All") df <- df %>% filter(kingdom_nm == input$s_kingdom)
    if (!is.null(input$s_phylum) && input$s_phylum != "All") df <- df %>% filter(phylum_nm == input$s_phylum)
    updateSelectizeInput(session, "s_class", choices = c("All", get_choices(df, "class_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$s_kingdom) && input$s_kingdom != "All") df <- df %>% filter(kingdom_nm == input$s_kingdom)
    if (!is.null(input$s_phylum) && input$s_phylum != "All") df <- df %>% filter(phylum_nm == input$s_phylum)
    if (!is.null(input$s_class) && input$s_class != "All") df <- df %>% filter(class_nm == input$s_class)
    updateSelectizeInput(session, "s_order", choices = c("All", get_choices(df, "order_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$s_kingdom) && input$s_kingdom != "All") df <- df %>% filter(kingdom_nm == input$s_kingdom)
    if (!is.null(input$s_phylum) && input$s_phylum != "All") df <- df %>% filter(phylum_nm == input$s_phylum)
    if (!is.null(input$s_class) && input$s_class != "All") df <- df %>% filter(class_nm == input$s_class)
    if (!is.null(input$s_order) && input$s_order != "All") df <- df %>% filter(order_nm == input$s_order)
    updateSelectizeInput(session, "s_family", choices = c("All", get_choices(df, "family")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$s_kingdom) && input$s_kingdom != "All") df <- df %>% filter(kingdom_nm == input$s_kingdom)
    if (!is.null(input$s_phylum) && input$s_phylum != "All") df <- df %>% filter(phylum_nm == input$s_phylum)
    if (!is.null(input$s_class) && input$s_class != "All") df <- df %>% filter(class_nm == input$s_class)
    if (!is.null(input$s_order) && input$s_order != "All") df <- df %>% filter(order_nm == input$s_order)
    if (!is.null(input$s_family) && input$s_family != "All") df <- df %>% filter(family == input$s_family)
    updateSelectizeInput(session, "s_genus", choices = c("All", get_choices(df, "genus_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$s_kingdom) && input$s_kingdom != "All") df <- df %>% filter(kingdom_nm == input$s_kingdom)
    if (!is.null(input$s_phylum) && input$s_phylum != "All") df <- df %>% filter(phylum_nm == input$s_phylum)
    if (!is.null(input$s_class) && input$s_class != "All") df <- df %>% filter(class_nm == input$s_class)
    if (!is.null(input$s_order) && input$s_order != "All") df <- df %>% filter(order_nm == input$s_order)
    if (!is.null(input$s_family) && input$s_family != "All") df <- df %>% filter(family == input$s_family)
    if (!is.null(input$s_genus) && input$s_genus != "All") df <- df %>% filter(genus_nm == input$s_genus)
    df <- df %>% filter(!is.na(species_id))
    updateSelectizeInput(session, "s_species", choices = c("All", get_choices(df, "species_id")),
                         selected = "All", server = TRUE)
  })
  
  # Zone choices don't depend on any other rank (a species can appear in more
  # than one zone), so this list is built straight from the full dataset.
  observe({
    updateSelectizeInput(session, "s_zone", choices = c("All", ZONE_CHOICES),
                         selected = "All", server = TRUE)
  })
  
  observeEvent(input$s_reset, {
    updateSelectizeInput(session, "s_kingdom", selected = "All")
    updateSelectizeInput(session, "s_phylum",  selected = "All")
    updateSelectizeInput(session, "s_class",   selected = "All")
    updateSelectizeInput(session, "s_order",   selected = "All")
    updateSelectizeInput(session, "s_family",  selected = "All")
    updateSelectizeInput(session, "s_genus",   selected = "All")
    updateSelectizeInput(session, "s_species", selected = "All")
    updateSelectizeInput(session, "s_zone",    selected = "All")
  })
  
  search_results <- reactive({
    df <- filtered()
    if (!is.null(input$s_kingdom) && input$s_kingdom != "All") df <- df %>% filter(kingdom_nm == input$s_kingdom)
    if (!is.null(input$s_phylum) && input$s_phylum != "All") df <- df %>% filter(phylum_nm == input$s_phylum)
    if (!is.null(input$s_class) && input$s_class != "All") df <- df %>% filter(class_nm == input$s_class)
    if (!is.null(input$s_order) && input$s_order != "All") df <- df %>% filter(order_nm == input$s_order)
    if (!is.null(input$s_family) && input$s_family != "All") df <- df %>% filter(family == input$s_family)
    if (!is.null(input$s_genus) && input$s_genus != "All") df <- df %>% filter(genus_nm == input$s_genus)
    if (!is.null(input$s_species) && input$s_species != "All") df <- df %>% filter(species_id == input$s_species)
    if (!is.null(input$s_zone) && input$s_zone != "All") df <- df %>% filter(zone == input$s_zone)
    df
  })
  
  output$search_count <- renderText({
    paste0(scales::comma(nrow(search_results())), " matching observations")
  })
  
  # Map of the current search results, reusing the shared make_map() function
  # (defined below, in the Map section) — coloured by Taxon Group and drawn
  # over the same HPPB / Arboretum / KTO boundary polygons as the Overview map.
  output$search_map <- renderLeaflet({ make_map(search_results()) })
  
  output$search_map_note <- renderText({
    df <- search_results()
    n_missing <- sum(!df$has_coord)
    paste0("Showing ", scales::comma(sum(df$has_coord)), " of ", scales::comma(nrow(df)),
           " matching observations. ", n_missing, " records without coordinates are not shown on the map ",
           "(they're still counted in the species list and the table below).")
  })
  
  # Species-level breakdown of the current search results — this is what
  # answers "what species are in this zone?" once a Zone is picked above.
  output$search_species_list <- renderUI({
    df <- search_results()
    sp_list <- df %>%
      filter(!is.na(species_id)) %>%
      group_by(species_id) %>%
      summarise(Observations = n(), display_name = dplyr::first(display_name),
                family = dplyr::first(family), .groups = "drop") %>%
      arrange(desc(Observations))
    
    if (nrow(sp_list) == 0) {
      return(tags$p(class = "value-note", "No species-level identifications match the current search."))
    }
    
    tagList(
      tags$p(class = "value-note mb-2",
             tags$strong(paste0(nrow(sp_list), " species"))),
      tags$div(style = "max-height:320px; overflow-y:auto; padding-right:4px;",
               tags$ol(class = "value-note", style = "padding-left:1.8rem; margin-bottom:0; list-style-position:outside;",
                       lapply(seq_len(nrow(sp_list)), function(i) {
                         tags$li(style = "padding-left:0.15rem;",
                                 tags$em(sp_list$display_name[i]), " \u2014 ",
                                 sp_list$family[i], " \u2014 ",
                                 scales::comma(sp_list$Observations[i]), " obs")
                       })
               )
      )
    )
  })
  
  output$search_table <- renderDT({
    df <- search_results() %>%
      mutate(
        Photo = ifelse(has_photo, paste0("<img src='", image_url, "' class='obs-thumb'/>"), ""),
        Link  = paste0("<a href='", url, "' target='_blank'>Open \u2197</a>")
      ) %>%
      select(Photo, Date = observed_on, Kingdom = kingdom_nm, Phylum = phylum_nm, Class = class_nm,
             Order = order_nm, Family = family, Genus = genus_nm, Species = display_name, Zone = zone,
             Location = place_guess, Observer = observer, Grade = grade_label, Link)
    datatable(df, escape = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "ftip",
                                                 language = list(search = "Search:", lengthMenu = "Show _MENU_ rows")), rownames = FALSE)
  })
  
  search_grid_page <- reactiveVal(1L)
  observeEvent(input$search_grid_goto, { search_grid_page(input$search_grid_goto) })
  
  output$search_grid <- renderUI({
    df <- search_results() %>% arrange(desc(observed_on))
    build_grid_page(df, function(d) {
      tagList(
        format(d$observed_on, "%d %b %Y"), " \u00b7 \U0001F5FA\uFE0F ", d$zone, tags$br(),
        d$family, " \u00b7 ", d$order_nm, tags$br(),
        if (!is.na(d$place_guess) && d$place_guess != "") tagList(d$place_guess, tags$br()),
        "By ", d$observer, " \u00b7 ", d$grade_label
      )
    }, page = search_grid_page(), page_input_id = "search_grid_goto")
  })
  
  # PIN gate for every download in the app: each visible button only opens a
  # modal asking for the PIN and remembers which download it was for
  # (pending_download). Once the PIN checks out, a second modal shows a real
  # downloadButton for that dataset, which the user clicks themselves. This
  # is deliberately a genuine user click (not a JS-triggered one) because
  # browsers/ad-blockers can silently block programmatically-triggered
  # downloads that happen after an async server round-trip.
  pending_download <- reactiveVal(NULL)
  
  ask_for_pin <- function(download_id) {
    pending_download(download_id)
    showModal(modalDialog(
      title = "\U0001F512 Masukkan PIN untuk mengunduh",
      passwordInput("dl_pin_input", NULL, placeholder = "PIN"),
      tags$p(class = "value-note mb-0",
             "Data ini hanya boleh diunduh dengan izin pemilik. Masukkan PIN yang diberikan."),
      footer = tagList(
        modalButton("Batal"),
        actionButton("dl_pin_submit", "Buka & Unduh", class = "btn-primary")
      ),
      easyClose = TRUE
    ))
  }
  
  observeEvent(input$dl_filtered_ask, { ask_for_pin("dl_filtered") })
  observeEvent(input$dl_search_ask,   { ask_for_pin("dl_search") })
  observeEvent(input$dl_pheno_ask,    { ask_for_pin("dl_pheno") })
  
  observeEvent(input$dl_pin_submit, {
    target <- pending_download()
    if (!is.null(input$dl_pin_input) && nzchar(DOWNLOAD_PIN) && identical(trimws(input$dl_pin_input), DOWNLOAD_PIN) && !is.null(target)) {
      # NOTE: we deliberately do NOT auto-trigger the hidden downloadButton
      # via JS here anymore. Programmatically clicking a link after an
      # async server round-trip is treated by many browsers (and ad
      # blockers / tracking-protection features) as a non-user-initiated
      # action and gets silently blocked -- no error, no download, nothing.
      # Instead we show a real downloadButton that the user clicks
      # themselves, which is a genuine user gesture and always works.
      removeModal()
      showModal(modalDialog(
        title = "\u2705 PIN benar",
        tags$p(class = "value-note mb-3", "Klik tombol di bawah untuk mengunduh file."),
        downloadButton(target, "\u2b07\uFE0F Unduh Sekarang", class = "btn-success w-100"),
        footer = modalButton("Tutup"),
        easyClose = TRUE
      ))
      pending_download(NULL)
    } else {
      showNotification("PIN salah \u2014 unduhan dibatalkan.", type = "error", duration = 4)
    }
  })
  
  output$dl_search <- downloadHandler(
    filename = function() paste0("hppb_taxon_search_", Sys.Date(), ".csv"),
    content  = function(file) {
      write_csv(search_results() %>% select(-any_of(c("display_name"))), file)
    }
  )
  
  # ── Phenology & Traits tab ─────────────────────────────────────────────
  # Cascading Family \u2192 Genus \u2192 Species dropdowns, scoped to only the
  # observations that actually carry phenology/trait data, plus independent
  # Month, Year and Seed Behavior filters.
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    updateSelectizeInput(session, "p_phylum", choices = c("All", get_choices(base, "phylum_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    if (!is.null(input$p_phylum) && input$p_phylum != "All") base <- base %>% filter(phylum_nm == input$p_phylum)
    updateSelectizeInput(session, "p_class", choices = c("All", get_choices(base, "class_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    if (!is.null(input$p_phylum) && input$p_phylum != "All") base <- base %>% filter(phylum_nm == input$p_phylum)
    if (!is.null(input$p_class) && input$p_class != "All") base <- base %>% filter(class_nm == input$p_class)
    updateSelectizeInput(session, "p_order", choices = c("All", get_choices(base, "order_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    if (!is.null(input$p_phylum) && input$p_phylum != "All") base <- base %>% filter(phylum_nm == input$p_phylum)
    if (!is.null(input$p_class) && input$p_class != "All") base <- base %>% filter(class_nm == input$p_class)
    if (!is.null(input$p_order) && input$p_order != "All") base <- base %>% filter(order_nm == input$p_order)
    updateSelectizeInput(session, "p_family", choices = c("All", get_choices(base, "family")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    if (!is.null(input$p_phylum) && input$p_phylum != "All") base <- base %>% filter(phylum_nm == input$p_phylum)
    if (!is.null(input$p_class) && input$p_class != "All") base <- base %>% filter(class_nm == input$p_class)
    if (!is.null(input$p_order) && input$p_order != "All") base <- base %>% filter(order_nm == input$p_order)
    if (!is.null(input$p_family) && input$p_family != "All") base <- base %>% filter(family == input$p_family)
    updateSelectizeInput(session, "p_genus", choices = c("All", get_choices(base, "genus_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    if (!is.null(input$p_phylum) && input$p_phylum != "All") base <- base %>% filter(phylum_nm == input$p_phylum)
    if (!is.null(input$p_class) && input$p_class != "All") base <- base %>% filter(class_nm == input$p_class)
    if (!is.null(input$p_order) && input$p_order != "All") base <- base %>% filter(order_nm == input$p_order)
    if (!is.null(input$p_family) && input$p_family != "All") base <- base %>% filter(family == input$p_family)
    if (!is.null(input$p_genus) && input$p_genus != "All") base <- base %>% filter(genus_nm == input$p_genus)
    updateSelectizeInput(session, "p_species", choices = c("All", get_choices(base, "species")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    month_choices <- intersect(month_labels, unique(as.character(base$mo_label)))
    updateSelectizeInput(session, "p_month", choices = c("All", month_choices), selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    year_choices <- sort(unique(base$yr))
    updateSelectizeInput(session, "p_year", choices = c("All", as.character(year_choices)),
                         selected = "All", server = TRUE)
  })
  
  observe({
    base <- obs_raw %>% filter(has_phenology, kingdom_nm == "Plantae")
    updateSelectizeInput(session, "p_seed", choices = c("All", get_choices(base, "seed_behavior")),
                         selected = "All", server = TRUE)
  })
  
  observeEvent(input$p_reset, {
    updateSelectizeInput(session, "p_phylum",  selected = "All")
    updateSelectizeInput(session, "p_class",   selected = "All")
    updateSelectizeInput(session, "p_order",   selected = "All")
    updateSelectizeInput(session, "p_family",  selected = "All")
    updateSelectizeInput(session, "p_genus",   selected = "All")
    updateSelectizeInput(session, "p_species", selected = "All")
    updateSelectizeInput(session, "p_month",   selected = "All")
    updateSelectizeInput(session, "p_year",    selected = "All")
    updateSelectizeInput(session, "p_seed",    selected = "All")
    updateSelectizeInput(session, "p_zone",    selected = "All")
  })
  
  pheno_data <- reactive({
    df <- filtered() %>% filter(has_phenology, kingdom_nm == "Plantae")
    if (!is.null(input$p_phylum) && input$p_phylum != "All") df <- df %>% filter(phylum_nm == input$p_phylum)
    if (!is.null(input$p_class) && input$p_class != "All") df <- df %>% filter(class_nm == input$p_class)
    if (!is.null(input$p_order) && input$p_order != "All") df <- df %>% filter(order_nm == input$p_order)
    if (!is.null(input$p_family) && input$p_family != "All") df <- df %>% filter(family == input$p_family)
    if (!is.null(input$p_genus) && input$p_genus != "All") df <- df %>% filter(genus_nm == input$p_genus)
    if (!is.null(input$p_species) && input$p_species != "All") df <- df %>% filter(species == input$p_species)
    if (!is.null(input$p_month) && input$p_month != "All") df <- df %>% filter(as.character(mo_label) == input$p_month)
    if (!is.null(input$p_year) && input$p_year != "All") df <- df %>% filter(as.character(yr) == input$p_year)
    if (!is.null(input$p_seed) && input$p_seed != "All") df <- df %>% filter(seed_behavior == input$p_seed)
    if (!is.null(input$p_zone) && input$p_zone != "All") df <- df %>% filter(zone == input$p_zone)
    df
  })
  
  output$pheno_kpi_row <- renderUI({
    df <- pheno_data()
    n_total     <- nrow(df)
    n_flow_cyc  <- sum(!is.na(df$flowering_cycle))
    n_seed      <- sum(!is.na(df$seed_behavior))
    fluidRow(
      column(4, kpi_card("\U0001F33F", scales::comma(n_total), "Records with Any Trait Data", forest_green)),
      column(4, kpi_card("\U0001F33A", scales::comma(n_flow_cyc), "Flowering-Cycle Records", mid_green)),
      column(4, kpi_card("\U0001F330", scales::comma(n_seed), "Seed-Behavior Records", earthy_brown))
    )
  })
  
  # Distribution map for the Phenology tab — reuses the shared make_map()
  # function (defined below, in the Map section), filtered to whatever
  # taxon/date/trait selection is currently active on this tab.
  output$pheno_map <- renderLeaflet({ make_map(pheno_data()) })
  
  output$pheno_map_note <- renderText({
    df <- pheno_data()
    n_missing <- sum(!df$has_coord)
    paste0("Showing ", scales::comma(sum(df$has_coord)), " of ", scales::comma(nrow(df)),
           " matching records. ", n_missing, " records without coordinates are not shown on the map.")
  })
  
  output$pheno_cycle_bar <- renderPlotly({
    df <- pheno_data() %>% filter(!is.na(flowering_cycle)) %>% count(flowering_cycle, sort = TRUE)
    validate(need(nrow(df) > 0, "No flowering phenology cycle data in the current filters."))
    plot_ly(df, x = ~reorder(flowering_cycle, n), y = ~n, type = "bar", marker = list(color = light_green)) %>%
      layout(xaxis = list(title = "", tickangle = -30), yaxis = list(title = "Observations"),
             font = list(family = "Inter"))
  })
  
  output$pheno_flowering_bar <- renderPlotly({
    df <- pheno_data() %>% filter(!is.na(flowering_phenology)) %>% count(flowering_phenology, sort = TRUE)
    validate(need(nrow(df) > 0, "No flowering phenology data in the current filters."))
    plot_ly(df, x = ~reorder(flowering_phenology, n), y = ~n, type = "bar", marker = list(color = accent_gold)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Observations"), font = list(family = "Inter"))
  })
  
  output$pheno_seed_bar <- renderPlotly({
    df <- pheno_data() %>% filter(!is.na(seed_behavior)) %>% count(seed_behavior, sort = TRUE)
    validate(need(nrow(df) > 0, "No seed behavior data in the current filters."))
    plot_ly(df, x = ~reorder(seed_behavior, n), y = ~n, type = "bar", marker = list(color = earthy_brown)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Observations"), font = list(family = "Inter"))
  })
  
  # ── Monthly pattern per phenology phase (peak season) ────────────────────
  # Heatmap of Month x Flowering-Phenology-Cycle so peak months per phase are
  # visible at a glance, plus a plain-text summary naming the peak month for
  # each phase explicitly.
  pheno_monthly_agg <- reactive({
    df <- pheno_data() %>% filter(!is.na(flowering_cycle))
    validate(need(nrow(df) > 0, "No flowering phenology cycle data in the current filters."))
    cycles <- sort(unique(df$flowering_cycle))
    full_grid <- expand.grid(mo_label = factor(month_labels, levels = month_labels),
                             flowering_cycle = cycles, stringsAsFactors = FALSE)
    counts <- df %>% count(mo_label, flowering_cycle)
    full_grid %>%
      left_join(counts, by = c("mo_label", "flowering_cycle")) %>%
      mutate(n = ifelse(is.na(n), 0, n))
  })
  
  output$pheno_monthly_heatmap <- renderPlotly({
    agg <- pheno_monthly_agg()
    wide <- agg %>% pivot_wider(names_from = mo_label, values_from = n) %>% arrange(flowering_cycle)
    z <- as.matrix(wide[, month_labels])
    
    plot_ly(
      x = month_labels, y = wide$flowering_cycle, z = z, type = "heatmap",
      colors = colorRamp(c(cream_dark, light_green, forest_green)),
      hovertemplate = "%{y} \u2014 %{x}: %{z} observations<extra></extra>"
    ) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = ""), font = list(family = "Inter"))
  })
  
  output$pheno_peak_summary <- renderUI({
    agg <- pheno_monthly_agg()
    peak <- agg %>%
      filter(n > 0) %>%
      group_by(flowering_cycle) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      arrange(desc(n))
    validate(need(nrow(peak) > 0, "No flowering phenology cycle data in the current filters."))
    
    tagList(
      tags$p(class = "value-note mb-1", tags$strong(
        "\U0001F4CC Peak month (highest number of observations) for each phenology phase:")),
      tags$ul(class = "value-note",
              lapply(seq_len(nrow(peak)), function(i) {
                tags$li(tags$strong(as.character(peak$flowering_cycle[i])), ": ",
                        as.character(peak$mo_label[i]), " (", peak$n[i], " observations)")
              })
      )
    )
  })
  
  output$pheno_table <- renderDT({
    df <- pheno_data() %>%
      mutate(
        Photo = ifelse(has_photo, paste0("<img src='", image_url, "' class='obs-thumb'/>"), ""),
        Link  = paste0("<a href='", url, "' target='_blank'>Open \u2197</a>")
      ) %>%
      select(Photo, Date = observed_on, Species = display_name,
             `Fern Phenology` = fern_phenology, `Flowering Phenology` = flowering_phenology,
             `Flowering Cycle` = flowering_cycle, `Reproductive Stage` = repro_stage,
             `Seed Behavior` = seed_behavior, Sex = sex_field,
             Observer = observer, Link)
    datatable(df, escape = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "ftip",
                                                 language = list(search = "Search:", lengthMenu = "Show _MENU_ rows")), rownames = FALSE)
  })
  
  pheno_grid_page <- reactiveVal(1L)
  observeEvent(input$pheno_grid_goto, { pheno_grid_page(input$pheno_grid_goto) })
  
  output$pheno_grid <- renderUI({
    df <- pheno_data() %>% arrange(desc(observed_on))
    build_grid_page(df, function(d) {
      tagList(
        format(d$observed_on, "%d %b %Y"), " \u00b7 \U0001F5FA\uFE0F ", d$zone, tags$br(),
        ifelse(is.na(d$flowering_cycle) | d$flowering_cycle == "", "", paste0("Cycle: ", d$flowering_cycle)), tags$br(),
        ifelse(is.na(d$repro_stage) | d$repro_stage == "", "", paste0("Stage: ", d$repro_stage)), tags$br(),
        ifelse(is.na(d$seed_behavior) | d$seed_behavior == "", "", paste0("Seed: ", d$seed_behavior)), tags$br(),
        "By ", d$observer
      )
    }, page = pheno_grid_page(), page_input_id = "pheno_grid_goto")
  })
  
  output$dl_pheno <- downloadHandler(
    filename = function() paste0("hppb_phenology_records_", Sys.Date(), ".csv"),
    content  = function(file) {
      write_csv(pheno_data() %>% select(-any_of(c("display_name"))), file)
    }
  )
  
  # NOTE: This reactive drives the Overview KPIs/charts and reflects whatever
  # sidebar filters are currently active. The "About" tab, by contrast,
  # intentionally summarizes obs_raw (the full, unfiltered dataset) as a fixed
  # reference. With filters at their defaults (full date range, all taxon
  # groups/grades, captive records NOT excluded) filtered() == obs_raw, so
  # Overview and About match. Changing any sidebar filter (including "Exclude
  # captive / cultivated records") will legitimately make Overview's numbers
  # diverge from the About tab's fixed totals -- that's expected filtering
  # behavior, not an inconsistency.
  filtered <- reactive({
    df <- obs_raw %>%
      filter(
        observed_on >= input$f_date[1],
        observed_on <= input$f_date[2],
        taxon_group %in% input$f_taxon,
        grade_label %in% input$f_grade
      )
    if (isTRUE(input$f_exclude_captive)) df <- df %>% filter(!captive)
    if (nzchar(trimws(input$f_search))) {
      q <- tolower(trimws(input$f_search))
      df <- df %>% filter(
        str_detect(tolower(species), fixed(q)) |
          str_detect(tolower(coalesce(common_nm, "")), fixed(q))
      )
    }
    df
  })
  
  # ── KPIs ─────────────────────────────────────────────────────────────────
  output$kpi_row <- renderUI({
    df <- filtered()
    n_obs      <- nrow(df)
    n_species  <- n_distinct(df$species_id[!is.na(df$species_id)])
    n_family   <- n_distinct(df$family[df$family != "Unknown"])
    n_observer <- n_distinct(df$observer)
    pct_research <- if (n_obs > 0) round(100 * sum(df$grade_label == "Research Grade") / n_obs, 1) else 0
    span_txt   <- if (n_obs > 0) paste0(format(min(df$observed_on), "%Y"), "\u2013", format(max(df$observed_on), "%Y")) else "-"
    
    status_class <- if (pct_research < 15) "status-kritis" else if (pct_research < 35) "status-moderat" else "status-baik"
    status_txt   <- if (pct_research < 15) "Needs ID \U0001F534" else if (pct_research < 35) "Moderate \U0001F7E1" else "Good \U0001F7E2"
    
    fluidRow(
      column(2, kpi_card("\U0001F4CA", scales::comma(n_obs), "Total Observations", forest_green, target = "obs")),
      column(2, kpi_card("\U0001F98B", scales::comma(n_species), "Total Species", accent_gold, target = "species")),
      column(2, kpi_card("\U0001F333", scales::comma(n_family), "Total Families", earthy_brown, target = "families")),
      column(2, kpi_card("\U0001F465", scales::comma(n_observer), "Contributors", mid_green, target = "contributors")),
      column(2, kpi_card("\U0001F5D3\uFE0F", span_txt, "Date Range", light_green, target = "dates")),
      column(2, do.call(div, c(
        kpi_click_attrs("grade"),
        list(style = paste0("border-left-color:", accent_red, ";"),
             div(class = "kpi-icon", "\u2705"),
             div(class = "kpi-value", paste0(pct_research, "%")),
             div(class = "kpi-label", "Research Grade"),
             div(class = "mt-1", tags$span(class = paste("status-badge", status_class), status_txt)),
             div(class = "kpi-hint", HTML("View data &rarr;")))
      )))
    )
  })
  
  # ── KPI drill-down: click a card on the Overview -> its data ───────────
  # kpiOpen()/kpiBack() (JS in the Overview tab) set input$kpi_open to the card
  # key, or "" to go back. kpi_view() holds the active key (NULL = normal charts).
  kpi_titles <- c(
    obs          = "All observations",
    species      = "Species",
    families     = "Families",
    contributors = "Contributors",
    dates        = "Observations by year",
    grade        = "Observations by quality grade"
  )
  kpi_view <- reactiveVal(NULL)
  
  observeEvent(input$kpi_open, {
    v <- input$kpi_open
    kpi_view(if (!is.null(v) && v %in% names(kpi_titles)) v else NULL)
  })
  
  output$kpi_data_open <- reactive(!is.null(kpi_view()))
  outputOptions(output, "kpi_data_open", suspendWhenHidden = FALSE)
  
  output$kpi_data_title <- renderUI({
    key <- req(kpi_view())
    tags$span("\U0001F4CB ", kpi_titles[[key]])
  })
  
  kpi_data <- reactive({
    key <- req(kpi_view())
    df  <- filtered()
    first_or_na <- function(x) { x <- x[!is.na(x)]; if (length(x)) x[1] else NA_character_ }
    link_html <- function(u) ifelse(!is.na(u) & u != "",
                                    paste0("<a href='", u, "' target='_blank'>Open \u2197</a>"), "")
    records <- function(d) {
      d %>% arrange(desc(observed_on)) %>%
        transmute(Date = observed_on, Species = display_name, `Taxon group` = taxon_group,
                  Family = family, Observer = observer, Grade = grade_label,
                  Link = link_html(url))
    }
    
    switch(key,
      obs = list(table = records(df), note = NULL),
      grade = {
        gr <- df %>% count(grade_label, sort = TRUE) %>%
          mutate(txt = paste0(grade_label, ": ", scales::comma(n), " (", round(100 * n / sum(n), 1), "%)"))
        list(table = records(df),
             note = paste0("Breakdown \u2014 ", paste(gr$txt, collapse = " \u00b7 "),
                           ". Use the Grade column filter to narrow the list."))
      },
      species = list(
        table = df %>% filter(!is.na(species_id)) %>% group_by(Species = species_id) %>%
          summarise(`Common name` = first_or_na(common_nm), Family = first_or_na(family),
                    Order = first_or_na(order_nm), `Taxon group` = first_or_na(taxon_group),
                    Observations = n(), `First seen` = min(observed_on), `Last seen` = max(observed_on),
                    .groups = "drop") %>%
          arrange(desc(Observations)),
        note = NULL),
      families = list(
        table = df %>% filter(family != "Unknown") %>% group_by(Family = family) %>%
          summarise(Order = first_or_na(order_nm), `Taxon group` = first_or_na(taxon_group),
                    Observations = n(), Species = n_distinct(species_id[!is.na(species_id)]),
                    .groups = "drop") %>%
          arrange(desc(Observations)),
        note = NULL),
      contributors = list(
        table = df %>% group_by(Contributor = observer) %>%
          summarise(Observations = n(), Species = n_distinct(species_id[!is.na(species_id)]),
                    `First observation` = min(observed_on), `Last observation` = max(observed_on),
                    .groups = "drop") %>%
          arrange(desc(Observations)),
        note = NULL),
      dates = list(
        table = df %>% group_by(Year = yr) %>%
          summarise(Observations = n(), Species = n_distinct(species_id[!is.na(species_id)]),
                    Contributors = n_distinct(observer), .groups = "drop") %>%
          arrange(Year),
        note = NULL)
    )
  })
  
  output$kpi_data_note <- renderUI({
    d <- kpi_data()
    tags$p(class = "value-note",
           paste0(scales::comma(nrow(d$table)), " rows for the current sidebar filters.",
                  if (!is.null(d$note)) paste0(" ", d$note) else ""))
  })
  
  output$kpi_table <- renderDT({
    tbl <- kpi_data()$table
    datatable(tbl, rownames = FALSE, filter = "top",
              escape = setdiff(names(tbl), "Link"),
              options = list(pageLength = 15, scrollX = TRUE, dom = "lfrtip"))
  })
  
  # ── Map (shared function) ──────────────────────────────────────────────
  # Shared base layers (tiles, boundary polygons, river, tracks) used by
  # every leaflet map in the app, so each map function only has to add its
  # own markers/legend on top.
  add_base_layers <- function(d) {
    m <- leaflet(d, options = leafletOptions(
           zoomControl      = TRUE,
           scrollWheelZoom  = TRUE,
           doubleClickZoom  = TRUE,
           dragging         = TRUE,
           touchZoom        = TRUE,
           minZoom          = 2
         )) %>%
      # NOTE: CartoDB.Positron was removed -- Carto now requires an API key for
      # its basemap tiles, which caused the "API KEY REQUIRED" watermark.
      # Esri.WorldGrayCanvas is a free, key-less light-grey replacement that
      # looks almost identical; OpenStreetMap is offered as a detailed option.
      addProviderTiles("Esri.WorldGrayCanvas", group = "Street Map") %>%
      addProviderTiles("OpenStreetMap.Mapnik", group = "OpenStreetMap") %>%
      addProviderTiles("Esri.WorldImagery",    group = "Satellite") %>%
      addProviderTiles("OpenTopoMap",          group = "Topographic")
    
    if (!is.null(hppb_border) && nrow(hppb_border) > 0) {
      present_loc <- intersect(names(location_colors), unique(hppb_border$Nama_Lokas))
      
      if (length(present_loc) > 0) {
        border_pal <- colorFactor(
          palette = unname(location_colors[present_loc]),
          domain  = present_loc
        )
        border_line_color <- ~border_pal(Nama_Lokas)
      } else {
        # Safety net: none of the Nama_Lokas values matched location_colors
        # (e.g. unexpected spelling) — draw every polygon in one colour
        # rather than silently drawing nothing.
        border_pal <- NULL
        border_line_color <- accent_gold
      }
      
      bb <- sf::st_bbox(hppb_border)
      m <- m %>%
        fitBounds(unname(bb["xmin"]), unname(bb["ymin"]),
                  unname(bb["xmax"]), unname(bb["ymax"])) %>%
        addPolygons(
          data        = hppb_border,
          fill        = FALSE,
          color       = border_line_color,
          weight      = 3,
          opacity     = 1,
          dashArray   = "6 4",
          group       = "Boundary",
          label       = ~Nama_Lokas
        )
      
      if (!is.null(border_pal)) {
        m <- m %>%
          addLegend("bottomleft", pal = border_pal, values = hppb_border$Nama_Lokas,
                    title = "Boundary", opacity = 0.9)
      }
    }
    
    if (!is.null(river_layer) && nrow(river_layer) > 0) {
      m <- m %>%
        addPolylines(
          data    = river_layer,
          color   = river_color,
          weight  = 3,
          opacity = 0.9,
          group   = "River",
          label   = "River"
        )
    }
    
    if (!is.null(tracks_layer) && nrow(tracks_layer) > 0) {
      track_pal <- colorFactor(
        palette = unname(track_colors[intersect(names(track_colors), unique(tracks_layer$track_name))]),
        domain  = intersect(names(track_colors), unique(tracks_layer$track_name))
      )
      m <- m %>%
        addPolylines(
          data    = tracks_layer,
          color   = ~track_pal(track_name),
          weight  = 3,
          opacity = 0.9,
          group   = "Track",
          label   = ~track_name
        )
    }
    m
  }
  
  # Adds the layers control + the JS that reflows any long legend (more than
  # 4 rows) into a compact 2-column layout, and returns the finished map.
  # Shared by every map function so new legends (Habitus, IUCN, etc.) get
  # the same compacting behaviour as the Taxon Group legend automatically.
  finalize_map <- function(m) {
    m %>%
      addLayersControl(
        baseGroups    = c("Street Map", "OpenStreetMap", "Satellite", "Topographic"),
        overlayGroups = c(
          if (!is.null(hppb_border) && nrow(hppb_border) > 0) "Boundary",
          if (!is.null(river_layer) && nrow(river_layer) > 0) "River",
          if (!is.null(tracks_layer) && nrow(tracks_layer) > 0) "Track"
        ),
        # Collapsed by default: shows only as a small icon, and expands on
        # hover/click instead of permanently occupying space above the map.
        options       = layersControlOptions(collapsed = TRUE),
        position      = "topright"
      ) %>%
      htmlwidgets::onRender("
        function(el, x) {
          // Reflow any legend with more than 4 rows into a compact
          // 2-column layout (the short Boundary legend is left untouched).
          var legends = el.querySelectorAll('.info.legend');
          legends.forEach(function(legend) {
            if (legend.dataset.compacted === 'true') return;
            var html = legend.innerHTML;
            var parts = html.split('<br>');
            var title = parts.shift();
            var rows = parts.filter(function(p) { return p.trim().length > 0; });
            if (rows.length <= 4) return;
            var rowsHtml = rows.map(function(r) {
              return '<div class=\"legend-row\">' + r + '</div>';
            }).join('');
            legend.innerHTML = '<div class=\"legend-title\">' + title + '</div>' +
                                '<div class=\"legend-grid\">' + rowsHtml + '</div>';
            legend.classList.add('legend-compact');
            legend.dataset.compacted = 'true';
          });
        }
      ")
  }
  
  make_map <- function(df) {
    d <- df %>% filter(has_coord)
    present <- intersect(names(taxon_colors), unique(d$taxon_group))  # keep taxon_colors order
    pal <- colorFactor(
      palette = unname(taxon_colors[present]),
      domain  = present
    )
    m <- add_base_layers(d)
    
    m <- m %>%
      addCircleMarkers(
        lng = ~longitude, lat = ~latitude,
        radius = 5, weight = 1, color = "#fff", fillOpacity = 0.85,
        fillColor = ~pal(taxon_group),
        clusterOptions = markerClusterOptions(
          maxClusterRadius = 45, showCoverageOnHover = FALSE,
          spiderfyOnMaxZoom = TRUE, disableClusteringAtZoom = 19),
        popup = ~paste0(
          if_else(has_photo, paste0("<img src='", image_url, "' style='width:100%;max-width:220px;border-radius:8px;margin-bottom:6px;'/><br/>"), ""),
          "<strong>", display_name, "</strong><br/>",
          "<em>", family, " \u00b7 ", order_nm, "</em><br/>",
          "\U0001F4C5 ", format(observed_on, "%d %b %Y"), "<br/>",
          "\U0001F464 ", observer, "<br/>",
          "<a href='", url, "' target='_blank'>View on iNaturalist \u2197</a>"
        )
      ) %>%
      addLegend("bottomright", pal = pal, values = ~taxon_group, title = "Taxon Group", opacity = 0.9)
    
    finalize_map(m)
  }
  
  output$map_overview <- renderLeaflet({ make_map(filtered()) })
  
  # Generic status map: colours points by any one categorical status field
  # (Habitus, IUCN Red List, CITES Appendix, Indonesian Protection Status)
  # instead of Taxon Group, and shows all four status fields together in the
  # popup so a single click reveals a point's full status picture. Used by
  # the Habitus & Conservation tab's map to answer "where are the most
  # trees, and what's their status?"
  make_status_map <- function(df, field, colors, legend_title) {
    d <- df %>% filter(has_coord)
    vals <- d[[field]]
    # Every distinct value in `vals` gets its own colour: known ones keep
    # their hand-picked colour, unknown ones get a colour from the spare
    # palette instead of all collapsing into the same grey (see
    # assign_status_colors()).
    full_colors <- assign_status_colors(vals, colors)
    pal <- colorFactor(palette = unname(full_colors[unique(as.character(vals))]),
                        domain  = unique(as.character(vals)))
    m <- add_base_layers(d)
    
    m <- m %>%
      addCircleMarkers(
        lng = ~longitude, lat = ~latitude,
        radius = 5, weight = 1, color = "#fff", fillOpacity = 0.85,
        fillColor = pal(vals),
        clusterOptions = markerClusterOptions(maxClusterRadius = 45, showCoverageOnHover = FALSE, spiderfyOnMaxZoom = TRUE, disableClusteringAtZoom = 19),
        popup = paste0(
          ifelse(d$has_photo, paste0("<img src='", d$image_url, "' style='width:100%;max-width:220px;border-radius:8px;margin-bottom:6px;'/><br/>"), ""),
          "<strong>", d$display_name, "</strong><br/>",
          "<em>", d$family, " \u00b7 ", d$order_nm, "</em><br/>",
          "\U0001F4C5 ", format(d$observed_on, "%d %b %Y"), " \u00b7 \U0001F5FA\uFE0F ", d$zone, "<br/>",
          "\U0001F343 Habitus: ", d$habitus, "<br/>",
          "\U0001F6E1\uFE0F IUCN: ", d$iucn_status, "<br/>",
          "\U0001F4DC CITES: ", d$cites_status, "<br/>",
          "\U0001F1EE\U0001F1E9 Indonesian Status: ", d$indo_protect, "<br/>",
          "<a href='", d$url, "' target='_blank'>View on iNaturalist \u2197</a>"
        )
      ) %>%
      addLegend("bottomright", pal = pal, values = vals, title = legend_title, opacity = 0.9)
    
    finalize_map(m)
  }
  # ── Overview: taxon composition sunburst (zoomable) ─────────────────────
  # 3 rings: Taxon Group -> Family -> Species. Click any segment to zoom in
  # (built-in Plotly sunburst behaviour); click the center to zoom back out.
  # Only observations identified down to species level appear as the
  # outermost (species) ring — the same rule the Taxonomy treemap uses.
  output$taxon_sunburst <- renderPlotly({
    df1 <- filtered() %>% count(taxon_group, name = "n") %>%
      mutate(label1 = ifelse(taxon_group %in% names(taxon_labels), taxon_labels[taxon_group], taxon_group))
    df2 <- filtered() %>% count(taxon_group, family, name = "n") %>%
      filter(family != "Unknown")
    df3 <- filtered() %>% filter(!is.na(species_id), family != "Unknown") %>%
      count(taxon_group, family, species_id, name = "n")
    
    ids_l1 <- df1$taxon_group
    ids_l2 <- paste(df2$taxon_group, df2$family, sep = " / ")
    ids_l3 <- paste(df3$taxon_group, df3$family, df3$species_id, sep = " / ")
    
    plot_ly(
      type    = "sunburst",
      ids     = c(ids_l1, ids_l2, ids_l3),
      labels  = c(df1$label1, df2$family, df3$species_id),
      parents = c(rep("", length(ids_l1)), df2$taxon_group,
                  paste(df3$taxon_group, df3$family, sep = " / ")),
      values  = c(df1$n, df2$n, df3$n),
      branchvalues = "total",
      marker  = list(colors = c(unname(taxon_colors[df1$taxon_group]),
                                 rep(cream_dark, nrow(df2)),
                                 rep(accent_gold, nrow(df3)))),
      hoverinfo = "label+value+percent parent"
    ) %>%
      layout(margin = list(t = 10, b = 10, l = 10, r = 10), font = list(family = "Inter"))
  })
  
  # ── Overview: top species (species-level identifications only) ──────────
  output$top_species_bar <- renderPlotly({
    df <- filtered() %>% filter(!is.na(species_id)) %>%
      count(species_id, sort = TRUE) %>% slice_head(n = 15) %>% arrange(n)
    plot_ly(df, x = ~n, y = ~factor(species_id, levels = species_id), type = "bar", orientation = "h",
            marker = list(color = mid_green)) %>%
      layout(xaxis = list(title = "Observations"), yaxis = list(title = ""),
             margin = list(l = 10), font = list(family = "Inter"))
  })
  
  # ── Overview: monthly trend ──────────────────────────────────────────────
  output$monthly_trend <- renderPlotly({
    df <- filtered() %>%
      mutate(ym = floor_date(observed_on, "month")) %>%
      count(ym)
    plot_ly(df, x = ~ym, y = ~n, type = "scatter", mode = "lines+markers",
            line = list(color = forest_green, width = 2),
            marker = list(color = accent_gold, size = 6)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Observations"),
             font = list(family = "Inter"))
  })
  
  # ── Diversity tab: cascading Kingdom \u2192 Species dropdowns, plus Year/Zone ──
  observe({
    updateSelectizeInput(session, "dv_kingdom",
                         choices = c("All", get_choices(obs_raw, "kingdom_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$dv_kingdom) && input$dv_kingdom != "All") df <- df %>% filter(kingdom_nm == input$dv_kingdom)
    updateSelectizeInput(session, "dv_phylum", choices = c("All", get_choices(df, "phylum_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$dv_kingdom) && input$dv_kingdom != "All") df <- df %>% filter(kingdom_nm == input$dv_kingdom)
    if (!is.null(input$dv_phylum) && input$dv_phylum != "All") df <- df %>% filter(phylum_nm == input$dv_phylum)
    updateSelectizeInput(session, "dv_class", choices = c("All", get_choices(df, "class_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$dv_kingdom) && input$dv_kingdom != "All") df <- df %>% filter(kingdom_nm == input$dv_kingdom)
    if (!is.null(input$dv_phylum) && input$dv_phylum != "All") df <- df %>% filter(phylum_nm == input$dv_phylum)
    if (!is.null(input$dv_class) && input$dv_class != "All") df <- df %>% filter(class_nm == input$dv_class)
    updateSelectizeInput(session, "dv_order", choices = c("All", get_choices(df, "order_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$dv_kingdom) && input$dv_kingdom != "All") df <- df %>% filter(kingdom_nm == input$dv_kingdom)
    if (!is.null(input$dv_phylum) && input$dv_phylum != "All") df <- df %>% filter(phylum_nm == input$dv_phylum)
    if (!is.null(input$dv_class) && input$dv_class != "All") df <- df %>% filter(class_nm == input$dv_class)
    if (!is.null(input$dv_order) && input$dv_order != "All") df <- df %>% filter(order_nm == input$dv_order)
    updateSelectizeInput(session, "dv_family", choices = c("All", get_choices(df, "family")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$dv_kingdom) && input$dv_kingdom != "All") df <- df %>% filter(kingdom_nm == input$dv_kingdom)
    if (!is.null(input$dv_phylum) && input$dv_phylum != "All") df <- df %>% filter(phylum_nm == input$dv_phylum)
    if (!is.null(input$dv_class) && input$dv_class != "All") df <- df %>% filter(class_nm == input$dv_class)
    if (!is.null(input$dv_order) && input$dv_order != "All") df <- df %>% filter(order_nm == input$dv_order)
    if (!is.null(input$dv_family) && input$dv_family != "All") df <- df %>% filter(family == input$dv_family)
    updateSelectizeInput(session, "dv_genus", choices = c("All", get_choices(df, "genus_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$dv_kingdom) && input$dv_kingdom != "All") df <- df %>% filter(kingdom_nm == input$dv_kingdom)
    if (!is.null(input$dv_phylum) && input$dv_phylum != "All") df <- df %>% filter(phylum_nm == input$dv_phylum)
    if (!is.null(input$dv_class) && input$dv_class != "All") df <- df %>% filter(class_nm == input$dv_class)
    if (!is.null(input$dv_order) && input$dv_order != "All") df <- df %>% filter(order_nm == input$dv_order)
    if (!is.null(input$dv_family) && input$dv_family != "All") df <- df %>% filter(family == input$dv_family)
    if (!is.null(input$dv_genus) && input$dv_genus != "All") df <- df %>% filter(genus_nm == input$dv_genus)
    df <- df %>% filter(!is.na(species_id))
    updateSelectizeInput(session, "dv_species", choices = c("All", get_choices(df, "species_id")),
                         selected = "All", server = TRUE)
  })
  
  # Year and Zone choices don't depend on the taxon rank chosen above, so
  # they're built straight from the full dataset.
  observe({
    updateSelectizeInput(session, "dv_year", choices = c("All", as.character(sort(unique(obs_raw$yr)))),
                         selected = "All", server = TRUE)
  })
  
  observe({
    updateSelectizeInput(session, "dv_zone", choices = c("All", ZONE_CHOICES),
                         selected = "All", server = TRUE)
  })
  
  observeEvent(input$dv_reset, {
    updateSelectizeInput(session, "dv_kingdom", selected = "All")
    updateSelectizeInput(session, "dv_phylum",  selected = "All")
    updateSelectizeInput(session, "dv_class",   selected = "All")
    updateSelectizeInput(session, "dv_order",   selected = "All")
    updateSelectizeInput(session, "dv_family",  selected = "All")
    updateSelectizeInput(session, "dv_genus",   selected = "All")
    updateSelectizeInput(session, "dv_species", selected = "All")
    updateSelectizeInput(session, "dv_year",    selected = "All")
    updateSelectizeInput(session, "dv_zone",    selected = "All")
  })
  
  # Taxon + Year narrowing only (no Zone) -- used by Beta Diversity below,
  # since that section compares zones against each other and would collapse
  # to a single zone if the Zone filter were applied to it too.
  dv_taxon_filtered <- reactive({
    df <- filtered()
    if (!is.null(input$dv_kingdom) && input$dv_kingdom != "All") df <- df %>% filter(kingdom_nm == input$dv_kingdom)
    if (!is.null(input$dv_phylum) && input$dv_phylum != "All") df <- df %>% filter(phylum_nm == input$dv_phylum)
    if (!is.null(input$dv_class) && input$dv_class != "All") df <- df %>% filter(class_nm == input$dv_class)
    if (!is.null(input$dv_order) && input$dv_order != "All") df <- df %>% filter(order_nm == input$dv_order)
    if (!is.null(input$dv_family) && input$dv_family != "All") df <- df %>% filter(family == input$dv_family)
    if (!is.null(input$dv_genus) && input$dv_genus != "All") df <- df %>% filter(genus_nm == input$dv_genus)
    if (!is.null(input$dv_species) && input$dv_species != "All") df <- df %>% filter(species_id == input$dv_species)
    if (!is.null(input$dv_year) && input$dv_year != "All") df <- df %>% filter(as.character(yr) == input$dv_year)
    df
  })
  
  # Taxon + Year + Zone -- used by everything else on the Diversity tab.
  dv_filtered <- reactive({
    df <- dv_taxon_filtered()
    if (!is.null(input$dv_zone) && input$dv_zone != "All") df <- df %>% filter(zone == input$dv_zone)
    df
  })
  
  # ── Diversity ────────────────────────────────────────────────────────────
  div_matrix <- reactive({
    req(input$div_group)
    df <- dv_filtered()
    build_matrix(df, input$div_group)
  })
  
  div_table <- reactive({
    mat <- div_matrix()
    validate(need(nrow(mat) > 0, "No data available for the current filters."))
    diversity_table(mat)
  })
  
  output$diversity_bar <- renderPlotly({
    dt <- div_table() %>% slice_head(n = 20)
    plot_ly(dt) %>%
      add_bars(x = ~Group, y = ~Richness, name = "Species Richness", marker = list(color = light_green)) %>%
      add_lines(x = ~Group, y = ~Shannon, name = "Shannon Index", yaxis = "y2",
                line = list(color = accent_red, width = 3), marker = list(color = accent_red)) %>%
      layout(
        yaxis  = list(title = "Species Richness"),
        yaxis2 = list(title = "Shannon Index", overlaying = "y", side = "right", rangemode = "tozero"),
        xaxis  = list(title = "", tickangle = -30),
        legend = list(orientation = "h", x = 0, y = 1.15),
        font   = list(family = "Inter")
      )
  })
  
  output$diversity_table <- renderDT({
    datatable(div_table(), options = list(pageLength = 8, scrollX = TRUE, dom = "ftip",
                                          language = list(search = "Search:", lengthMenu = "Show _MENU_ rows")),
              rownames = FALSE)
  })
  
  output$rank_abundance <- renderPlotly({
    df <- dv_filtered() %>% filter(!is.na(species_id)) %>%
      count(species_id, sort = TRUE) %>%
      mutate(rank = row_number())
    plot_ly(df, x = ~rank, y = ~n, type = "scatter", mode = "lines+markers",
            line = list(color = earthy_brown), marker = list(size = 4, color = accent_gold)) %>%
      layout(xaxis = list(title = "Species Rank"),
             yaxis = list(title = "Observations (log scale)", type = "log"),
             font = list(family = "Inter"))
  })
  
  output$accumulation_curve <- renderPlotly({
    df <- dv_filtered() %>% filter(!is.na(species_id)) %>%
      mutate(ym = floor_date(observed_on, "month"))
    mat <- df %>% count(ym, species_id) %>%
      pivot_wider(names_from = species_id, values_from = n, values_fill = 0) %>%
      arrange(ym)
    validate(need(nrow(mat) >= 2, "Needs observations in at least 2 different months for this chart."))
    ym_seq <- mat$ym
    m <- as.matrix(mat %>% select(-ym))
    sac <- tryCatch(specaccum(m, method = "collector"), error = function(e) NULL)
    if (is.null(sac)) {
      cum <- cumsum(rowSums(m > 0))
      plot_ly(x = ym_seq, y = cum, type = "scatter", mode = "lines",
              line = list(color = forest_green, width = 2)) %>%
        layout(xaxis = list(title = ""), yaxis = list(title = "Cumulative Species"), font = list(family = "Inter"))
    } else {
      plot_ly(x = ym_seq, y = sac$richness, type = "scatter", mode = "lines+markers",
              line = list(color = forest_green, width = 2), marker = list(color = light_green)) %>%
        layout(xaxis = list(title = ""), yaxis = list(title = "Cumulative Species"), font = list(family = "Inter"))
    }
  })
  
  # ── Beta diversity between zones ────────────────────────────────────────
  # Bray-Curtis dissimilarity between the three boundary zones, computed on
  # a zone x species matrix from the currently filtered data.
  beta_dist <- reactive({
    df <- dv_taxon_filtered() %>% filter(zone %in% c("Arboretum", "HPPB", "KTO"))
    mat <- build_matrix(df, "zone")
    validate(need(nrow(mat) >= 2,
                  "Need observations from at least 2 zones (with the boundary shapefile loaded) for beta diversity."))
    vegan::vegdist(mat, method = "bray")
  })
  
  output$beta_heatmap <- renderPlotly({
    d <- as.matrix(beta_dist())
    plot_ly(
      x = colnames(d), y = rownames(d), z = d, type = "heatmap",
      colors = colorRamp(c(cream, forest_green)),
      zmin = 0, zmax = 1,
      text = matrix(sprintf("%.3f", d), nrow(d)), texttemplate = "%{text}",
      hovertemplate = "%{y} vs %{x}: %{z:.3f}<extra></extra>"
    ) %>%
      layout(font = list(family = "Inter"), xaxis = list(title = ""), yaxis = list(title = ""))
  })
  
  output$beta_table <- renderDT({
    d <- as.matrix(beta_dist())
    df_out <- as.data.frame(round(d, 3))
    datatable(df_out, options = list(dom = "t", scrollX = TRUE), rownames = TRUE)
  })
  
  # ── Taxonomy ──────────────────────────────────────────────────────────────
  output$taxonomy_treemap <- renderPlotly({
    # 3-level treemap: Order > Family > Species (click to zoom down to species)
    # Only observations identified to species level appear as species leaves.
    df3 <- filtered() %>% filter(!is.na(species_id)) %>%
      count(order_nm, family, species_id, name = "n") %>%
      filter(order_nm != "Unknown")
    
    ids_ordo   <- unique(df3$order_nm)
    ids_famili <- unique(paste(df3$order_nm, df3$family, sep = " / "))
    fam_lookup <- df3 %>% distinct(order_nm, family)
    ids_spesies <- paste(df3$order_nm, df3$family, df3$species_id, sep = " / ")
    
    vals_ordo   <- sapply(ids_ordo, function(o) sum(df3$n[df3$order_nm == o]))
    vals_famili <- sapply(seq_len(nrow(fam_lookup)), function(i) {
      sum(df3$n[df3$order_nm == fam_lookup$order_nm[i] & df3$family == fam_lookup$family[i]])
    })
    parents_famili <- fam_lookup$order_nm
    labels_famili  <- fam_lookup$family
    
    plot_ly(
      type    = "treemap",
      ids     = c(ids_ordo, ids_famili, ids_spesies),
      labels  = c(ids_ordo, labels_famili, df3$species_id),
      parents = c(rep("", length(ids_ordo)), parents_famili, paste(df3$order_nm, df3$family, sep = " / ")),
      values  = c(vals_ordo, vals_famili, df3$n),
      marker  = list(colors = c(rep(mid_green, length(ids_ordo)),
                                rep(light_green, length(ids_famili)),
                                rep(accent_gold, nrow(df3)))),
      source  = "taxonomy_treemap"
    ) %>%
      layout(font = list(family = "Inter")) %>%
      event_register("plotly_click")
  })
  
  # Which node was last clicked on the taxonomy treemap (NULL = nothing yet,
  # i.e. show the top-level view). A manual "Back to Orders" reset is also
  # provided since resetting the treemap's own zoom doesn't always fire a
  # normal click event.
  taxo_selected <- reactiveVal(NULL)
  
  observeEvent(event_data("plotly_click", source = "taxonomy_treemap"), {
    ed <- event_data("plotly_click", source = "taxonomy_treemap")
    if (!is.null(ed) && !is.null(ed$id)) taxo_selected(ed$id[1])
  })
  
  observeEvent(input$taxo_reset, {
    taxo_selected(NULL)
  })
  
  # Re-derive the drill-down view whenever the click selection or the global
  # filters change: root -> Top 15 Orders; an Order clicked -> Top 15
  # Families within it; a Family (or Species leaf) clicked -> Top 15 Species
  # within that family.
  taxo_view <- reactive({
    df <- filtered() %>% filter(!is.na(species_id), order_nm != "Unknown")
    sel <- taxo_selected()
    
    if (is.null(sel)) {
      validate(need(nrow(df) > 0, "No data for the current filters."))
      tbl <- df %>% count(order_nm, sort = TRUE) %>% slice_head(n = 15) %>%
        mutate(Percentage = paste0(round(100 * n / nrow(df), 1), "%")) %>%
        rename(Order = order_nm, Observations = n)
      return(list(title = "Top 15 Orders", table = tbl))
    }
    
    parts <- strsplit(sel, " / ", fixed = TRUE)[[1]]
    
    if (length(parts) == 1) {
      ord <- parts[1]
      sub <- df %>% filter(order_nm == ord)
      validate(need(nrow(sub) > 0, paste0("No data for ", ord, " in the current filters.")))
      tbl <- sub %>% count(family, sort = TRUE) %>% slice_head(n = 15) %>%
        mutate(Percentage = paste0(round(100 * n / nrow(sub), 1), "%")) %>%
        rename(Family = family, Observations = n)
      return(list(title = paste0("Top 15 Families in ", ord), table = tbl))
    }
    
    ord <- parts[1]; fam <- parts[2]
    sub <- df %>% filter(order_nm == ord, family == fam)
    validate(need(nrow(sub) > 0, paste0("No data for ", ord, " / ", fam, " in the current filters.")))
    tbl <- sub %>% count(species_id, sort = TRUE) %>% slice_head(n = 15) %>%
      mutate(Percentage = paste0(round(100 * n / nrow(sub), 1), "%")) %>%
      rename(Species = species_id, Observations = n)
    list(title = paste0("Top 15 Species in ", ord, " / ", fam), table = tbl)
  })
  
  output$taxo_table_header <- renderUI({
    v <- taxo_view()
    div(style = "display:flex; justify-content:space-between; align-items:center; width:100%;",
        tags$span("\U0001F3C6 ", v$title),
        if (!is.null(taxo_selected()))
          actionLink("taxo_reset", "\u21BB Back to Orders", style = "font-size:0.78rem; white-space:nowrap;")
    )
  })
  
  output$family_table <- renderDT({
    v <- taxo_view()
    datatable(v$table, options = list(pageLength = 15, dom = "ft",
                                      language = list(search = "Search:")), rownames = FALSE)
  })
  
  # ── Observations vs. Species Richness by Order (with taxon picker) ───────
  observe({
    df <- filtered() %>% filter(order_nm != "Unknown")
    updateSelectizeInput(session, "taxo_pick_order", choices = c("All", get_choices(df, "order_nm")),
                         selected = "All", server = TRUE)
  })
  
  output$taxo_obs_species_bar <- renderPlotly({
    df <- filtered() %>% filter(order_nm != "Unknown")
    validate(need(nrow(df) > 0, "No data for the current filters."))
    agg <- df %>%
      group_by(order_nm) %>%
      summarise(Observations = n(),
                Species = n_distinct(species_id[!is.na(species_id)]),
                .groups = "drop") %>%
      arrange(desc(Observations)) %>%
      slice_head(n = 15)
    
    plot_ly(agg, x = ~reorder(order_nm, Observations), y = ~Observations, type = "bar",
            name = "Observations", marker = list(color = forest_green)) %>%
      add_trace(y = ~Species, name = "Species", marker = list(color = accent_gold)) %>%
      layout(barmode = "group",
             xaxis  = list(title = "", tickangle = -30),
             yaxis  = list(title = "Count"),
             legend = list(orientation = "h", x = 0.25, y = 1.12),
             font   = list(family = "Inter"))
  })
  
  output$taxo_pick_summary <- renderUI({
    sel    <- input$taxo_pick_order
    df_all <- filtered() %>% filter(order_nm != "Unknown")
    total_obs <- nrow(df_all)
    total_sp  <- n_distinct(df_all$species_id[!is.na(df_all$species_id)])
    
    if (is.null(sel) || sel == "All") {
      return(tags$p(class = "value-note mt-2",
                    "Select an Order from the dropdown above to see the number of observations, ",
                    "number of species, and their percentage of the total observations ",
                    "(based on the currently active filters)."))
    }
    
    sub   <- df_all %>% filter(order_nm == sel)
    n_obs <- nrow(sub)
    n_sp  <- n_distinct(sub$species_id[!is.na(sub$species_id)])
    pct_obs <- if (total_obs > 0) round(100 * n_obs / total_obs, 1) else 0
    pct_sp  <- if (total_sp  > 0) round(100 * n_sp  / total_sp,  1) else 0
    
    # Per-species breakdown (name + observation count), most-observed first.
    sp_list <- sub %>%
      filter(!is.na(species_id)) %>%
      group_by(species_id) %>%
      summarise(Observations = n(), display_name = dplyr::first(display_name), .groups = "drop") %>%
      arrange(desc(Observations))
    
    tagList(
      fluidRow(class = "mt-2",
               column(6, kpi_card("\U0001F4CB", scales::comma(n_obs),
                                  paste0(pct_obs, "% of Total Observations"), forest_green)),
               column(6, kpi_card("\U0001F33F", scales::comma(n_sp),
                                  paste0(pct_sp, "% of Total Species"), accent_gold))
      ),
      if (nrow(sp_list) > 0) {
        tagList(
          tags$p(class = "value-note mt-3 mb-1",
                 tags$strong(paste0("\U0001F343 List of ", nrow(sp_list), " Species in Order \"", sel, "\":"))),
          tags$div(style = "max-height:260px; overflow-y:auto; padding-right:4px;",
                   tags$ol(class = "value-note", style = "padding-left:1.8rem; margin-bottom:0; list-style-position:outside;",
                           lapply(seq_len(nrow(sp_list)), function(i) {
                             tags$li(style = "padding-left:0.15rem;",
                                     tags$em(sp_list$display_name[i]), " \u2014 ",
                                     scales::comma(sp_list$Observations[i]), " obs")
                           })
                   )
          )
        )
      } else {
        tags$p(class = "value-note mt-3",
               "No species-level identifications for this order in the current filters.")
      }
    )
  })
  
  # ── Taxonomy tab: cascading Kingdom → Species explorer ───────────────────
  # Same cascading-dropdown pattern as the Taxon Search tab (s_kingdom …
  # s_species): each level's choices depend on every ancestor level picked
  # above it. Dropdown choices are built from the full dataset (obs_raw) so
  # the lists don't shrink out from under the person as they narrow down;
  # the actual summary below applies these picks on top of filtered().
  observe({
    updateSelectizeInput(session, "tx_kingdom",
                         choices = c("All", get_choices(obs_raw, "kingdom_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$tx_kingdom) && input$tx_kingdom != "All") df <- df %>% filter(kingdom_nm == input$tx_kingdom)
    updateSelectizeInput(session, "tx_phylum", choices = c("All", get_choices(df, "phylum_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$tx_kingdom) && input$tx_kingdom != "All") df <- df %>% filter(kingdom_nm == input$tx_kingdom)
    if (!is.null(input$tx_phylum) && input$tx_phylum != "All") df <- df %>% filter(phylum_nm == input$tx_phylum)
    updateSelectizeInput(session, "tx_class", choices = c("All", get_choices(df, "class_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$tx_kingdom) && input$tx_kingdom != "All") df <- df %>% filter(kingdom_nm == input$tx_kingdom)
    if (!is.null(input$tx_phylum) && input$tx_phylum != "All") df <- df %>% filter(phylum_nm == input$tx_phylum)
    if (!is.null(input$tx_class) && input$tx_class != "All") df <- df %>% filter(class_nm == input$tx_class)
    updateSelectizeInput(session, "tx_order", choices = c("All", get_choices(df, "order_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$tx_kingdom) && input$tx_kingdom != "All") df <- df %>% filter(kingdom_nm == input$tx_kingdom)
    if (!is.null(input$tx_phylum) && input$tx_phylum != "All") df <- df %>% filter(phylum_nm == input$tx_phylum)
    if (!is.null(input$tx_class) && input$tx_class != "All") df <- df %>% filter(class_nm == input$tx_class)
    if (!is.null(input$tx_order) && input$tx_order != "All") df <- df %>% filter(order_nm == input$tx_order)
    updateSelectizeInput(session, "tx_family", choices = c("All", get_choices(df, "family")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$tx_kingdom) && input$tx_kingdom != "All") df <- df %>% filter(kingdom_nm == input$tx_kingdom)
    if (!is.null(input$tx_phylum) && input$tx_phylum != "All") df <- df %>% filter(phylum_nm == input$tx_phylum)
    if (!is.null(input$tx_class) && input$tx_class != "All") df <- df %>% filter(class_nm == input$tx_class)
    if (!is.null(input$tx_order) && input$tx_order != "All") df <- df %>% filter(order_nm == input$tx_order)
    if (!is.null(input$tx_family) && input$tx_family != "All") df <- df %>% filter(family == input$tx_family)
    updateSelectizeInput(session, "tx_genus", choices = c("All", get_choices(df, "genus_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$tx_kingdom) && input$tx_kingdom != "All") df <- df %>% filter(kingdom_nm == input$tx_kingdom)
    if (!is.null(input$tx_phylum) && input$tx_phylum != "All") df <- df %>% filter(phylum_nm == input$tx_phylum)
    if (!is.null(input$tx_class) && input$tx_class != "All") df <- df %>% filter(class_nm == input$tx_class)
    if (!is.null(input$tx_order) && input$tx_order != "All") df <- df %>% filter(order_nm == input$tx_order)
    if (!is.null(input$tx_family) && input$tx_family != "All") df <- df %>% filter(family == input$tx_family)
    if (!is.null(input$tx_genus) && input$tx_genus != "All") df <- df %>% filter(genus_nm == input$tx_genus)
    df <- df %>% filter(!is.na(species_id))
    updateSelectizeInput(session, "tx_species", choices = c("All", get_choices(df, "species_id")),
                         selected = "All", server = TRUE)
  })
  
  observeEvent(input$tx_reset, {
    updateSelectizeInput(session, "tx_kingdom", selected = "All")
    updateSelectizeInput(session, "tx_phylum",  selected = "All")
    updateSelectizeInput(session, "tx_class",   selected = "All")
    updateSelectizeInput(session, "tx_order",   selected = "All")
    updateSelectizeInput(session, "tx_family",  selected = "All")
    updateSelectizeInput(session, "tx_genus",   selected = "All")
    updateSelectizeInput(session, "tx_species", selected = "All")
  })
  
  tx_result <- reactive({
    df <- filtered()
    if (!is.null(input$tx_kingdom) && input$tx_kingdom != "All") df <- df %>% filter(kingdom_nm == input$tx_kingdom)
    if (!is.null(input$tx_phylum) && input$tx_phylum != "All") df <- df %>% filter(phylum_nm == input$tx_phylum)
    if (!is.null(input$tx_class) && input$tx_class != "All") df <- df %>% filter(class_nm == input$tx_class)
    if (!is.null(input$tx_order) && input$tx_order != "All") df <- df %>% filter(order_nm == input$tx_order)
    if (!is.null(input$tx_family) && input$tx_family != "All") df <- df %>% filter(family == input$tx_family)
    if (!is.null(input$tx_genus) && input$tx_genus != "All") df <- df %>% filter(genus_nm == input$tx_genus)
    if (!is.null(input$tx_species) && input$tx_species != "All") df <- df %>% filter(species_id == input$tx_species)
    df
  })
  
  output$tx_taxon_summary <- renderUI({
    picks <- list(input$tx_kingdom, input$tx_phylum, input$tx_class, input$tx_order,
                   input$tx_family, input$tx_genus, input$tx_species)
    any_selected <- any(vapply(picks, function(x) !is.null(x) && x != "All", logical(1)))
    
    df_all    <- filtered()
    total_obs <- nrow(df_all)
    total_sp  <- n_distinct(df_all$species_id[!is.na(df_all$species_id)])
    
    if (!any_selected) {
      return(tags$p(class = "value-note mt-2",
                    "Pick a Kingdom above (and optionally narrow further down to Species) to see the ",
                    "number of observations, number of species, and their percentage of the total ",
                    "observations (based on the currently active filters)."))
    }
    
    sub   <- tx_result()
    n_obs <- nrow(sub)
    n_sp  <- n_distinct(sub$species_id[!is.na(sub$species_id)])
    pct_obs <- if (total_obs > 0) round(100 * n_obs / total_obs, 1) else 0
    pct_sp  <- if (total_sp  > 0) round(100 * n_sp  / total_sp,  1) else 0
    
    # The lowest rank that was actually narrowed, just for the heading text.
    rank_labels <- c(tx_kingdom = "Kingdom", tx_phylum = "Phylum", tx_class = "Class",
                     tx_order = "Order", tx_family = "Family", tx_genus = "Genus", tx_species = "Species")
    rank_ids    <- c("tx_kingdom", "tx_phylum", "tx_class", "tx_order", "tx_family", "tx_genus", "tx_species")
    picked_idx  <- which(vapply(rank_ids, function(id) !is.null(input[[id]]) && input[[id]] != "All", logical(1)))
    lowest_txt  <- if (length(picked_idx) > 0) {
      last_id <- rank_ids[max(picked_idx)]
      paste0(rank_labels[[last_id]], " \u201c", input[[last_id]], "\u201d")
    } else "Selection"
    
    sp_list <- sub %>%
      filter(!is.na(species_id)) %>%
      group_by(species_id) %>%
      summarise(Observations = n(), display_name = dplyr::first(display_name), .groups = "drop") %>%
      arrange(desc(Observations))
    
    tagList(
      tags$p(class = "value-note mb-2", tags$strong(paste0("\U0001F52C ", lowest_txt))),
      fluidRow(
               column(6, kpi_card("\U0001F4CB", scales::comma(n_obs),
                                  paste0(pct_obs, "% of Total Observations"), forest_green)),
               column(6, kpi_card("\U0001F98B", scales::comma(n_sp),
                                  paste0(pct_sp, "% of Total Species"), accent_gold))
      ),
      if (nrow(sp_list) > 0) {
        tagList(
          tags$p(class = "value-note mt-3 mb-1",
                 tags$strong(paste0("\U0001F333 List of ", nrow(sp_list), " Species:"))),
          tags$div(style = "max-height:300px; overflow-y:auto; padding-right:4px;",
                   tags$ol(class = "value-note", style = "padding-left:1.8rem; margin-bottom:0; list-style-position:outside;",
                           lapply(seq_len(nrow(sp_list)), function(i) {
                             tags$li(style = "padding-left:0.15rem;",
                                     tags$em(sp_list$display_name[i]), " \u2014 ",
                                     scales::comma(sp_list$Observations[i]), " obs")
                           })
                   )
          )
        )
      } else {
        tags$p(class = "value-note mt-3",
               "No species-level identifications for this selection in the current filters.")
      }
    )
  })
  
  # ── Habitus & Conservation tab: Kingdom → Family taxonomic filter ────────
  # Cascading dropdowns, same pattern as the Taxon Search tab. Selecting a
  # rank here narrows the data feeding all four donut charts below (Habitus,
  # IUCN, CITES, Indonesian Protection Status) on top of the global sidebar
  # filters.
  observe({
    updateSelectizeInput(session, "st_kingdom",
                         choices = c("All", get_choices(obs_raw, "kingdom_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$st_kingdom) && input$st_kingdom != "All") df <- df %>% filter(kingdom_nm == input$st_kingdom)
    updateSelectizeInput(session, "st_phylum", choices = c("All", get_choices(df, "phylum_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$st_kingdom) && input$st_kingdom != "All") df <- df %>% filter(kingdom_nm == input$st_kingdom)
    if (!is.null(input$st_phylum) && input$st_phylum != "All") df <- df %>% filter(phylum_nm == input$st_phylum)
    updateSelectizeInput(session, "st_class", choices = c("All", get_choices(df, "class_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$st_kingdom) && input$st_kingdom != "All") df <- df %>% filter(kingdom_nm == input$st_kingdom)
    if (!is.null(input$st_phylum) && input$st_phylum != "All") df <- df %>% filter(phylum_nm == input$st_phylum)
    if (!is.null(input$st_class) && input$st_class != "All") df <- df %>% filter(class_nm == input$st_class)
    updateSelectizeInput(session, "st_order", choices = c("All", get_choices(df, "order_nm")),
                         selected = "All", server = TRUE)
  })
  
  observe({
    df <- obs_raw
    if (!is.null(input$st_kingdom) && input$st_kingdom != "All") df <- df %>% filter(kingdom_nm == input$st_kingdom)
    if (!is.null(input$st_phylum) && input$st_phylum != "All") df <- df %>% filter(phylum_nm == input$st_phylum)
    if (!is.null(input$st_class) && input$st_class != "All") df <- df %>% filter(class_nm == input$st_class)
    if (!is.null(input$st_order) && input$st_order != "All") df <- df %>% filter(order_nm == input$st_order)
    updateSelectizeInput(session, "st_family", choices = c("All", get_choices(df, "family")),
                         selected = "All", server = TRUE)
  })
  
  # Zone choices don't depend on the taxonomic ranks above.
  observe({
    updateSelectizeInput(session, "st_zone", choices = c("All", ZONE_CHOICES),
                         selected = "All", server = TRUE)
  })
  
  observeEvent(input$st_reset, {
    updateSelectizeInput(session, "st_kingdom", selected = "All")
    updateSelectizeInput(session, "st_phylum",  selected = "All")
    updateSelectizeInput(session, "st_class",   selected = "All")
    updateSelectizeInput(session, "st_order",   selected = "All")
    updateSelectizeInput(session, "st_family",  selected = "All")
    updateSelectizeInput(session, "st_zone",    selected = "All")
  })
  
  # Data feeding every chart on this tab: global sidebar filters + the
  # Kingdom → Family taxonomic filter + Zone filter above.
  status_filtered <- reactive({
    df <- filtered()
    if (!is.null(input$st_kingdom) && input$st_kingdom != "All") df <- df %>% filter(kingdom_nm == input$st_kingdom)
    if (!is.null(input$st_phylum) && input$st_phylum != "All") df <- df %>% filter(phylum_nm == input$st_phylum)
    if (!is.null(input$st_class) && input$st_class != "All") df <- df %>% filter(class_nm == input$st_class)
    if (!is.null(input$st_order) && input$st_order != "All") df <- df %>% filter(order_nm == input$st_order)
    if (!is.null(input$st_family) && input$st_family != "All") df <- df %>% filter(family == input$st_family)
    if (!is.null(input$st_zone) && input$st_zone != "All") df <- df %>% filter(zone == input$st_zone)
    df
  })
  
  # ── Where & With What Status: status_map (uses make_status_map, defined
  # in the Map section further below) ──────────────────────────────────────
  status_map_field_labels <- c(
    habitus      = "Habitus",
    iucn_status  = "IUCN Red List Status",
    cites_status = "CITES Appendix",
    indo_protect = "Indonesian Protection Status"
  )
  status_map_field_colors <- list(
    habitus      = habitus_colors,
    iucn_status  = iucn_colors,
    cites_status = cites_colors,
    indo_protect = indo_protect_colors
  )
  # Each status field has its own "pick one category" dropdown further down
  # this tab (habitus_pick, iucn_pick, cites_pick, indo_pick). Whichever
  # field the map is currently coloured by, its matching dropdown also
  # narrows the map down to just that one category — e.g. colour by
  # Habitus and pick "Tree" to see only tree points; colour by IUCN Status
  # and pick "LC" to see only Least Concern points.
  status_map_pick_input <- function(field) {
    switch(field,
      habitus      = input$habitus_pick,
      iucn_status  = input$iucn_pick,
      cites_status = input$cites_pick,
      indo_protect = input$indo_pick,
      NULL
    )
  }
  
  status_map_data <- reactive({
    field <- input$status_map_var
    if (is.null(field) || !(field %in% names(status_map_field_colors))) field <- "habitus"
    df  <- status_filtered()
    # Habitus (plant growth form) only ever applies to Kingdom Plantae — the
    # donut/picker below already restrict to Plantae, so the map does the
    # same here, otherwise every non-plant record would sit in the map as an
    # uninformative "Not Known" point and clutter the Habitus view.
    if (field == "habitus") df <- df %>% filter(taxon_group == "Plantae")
    sel <- status_map_pick_input(field)
    if (!is.null(sel) && sel != "All") df <- df %>% filter(.data[[field]] == sel)
    df
  })
  
  output$status_map <- renderLeaflet({
    field <- input$status_map_var
    if (is.null(field) || !(field %in% names(status_map_field_colors))) field <- "habitus"
    make_status_map(status_map_data(), field, status_map_field_colors[[field]], status_map_field_labels[[field]])
  })
  
  output$status_map_note <- renderText({
    df    <- status_map_data()
    field <- input$status_map_var
    if (is.null(field) || !(field %in% names(status_map_field_labels))) field <- "habitus"
    sel <- status_map_pick_input(field)
    n_missing <- sum(!df$has_coord)
    scope_txt <- if (!is.null(sel) && sel != "All") paste0(" (", status_map_field_labels[[field]], " = \"", sel, "\" only)") else ""
    kingdom_txt <- if (field == "habitus") " Habitus only applies to Kingdom Plantae, so non-plant records are excluded here." else ""
    paste0("Showing ", scales::comma(sum(df$has_coord)), " of ", scales::comma(nrow(df)),
           " matching observations, coloured by ", status_map_field_labels[[field]], scope_txt, ". ",
           n_missing, " records without coordinates are not shown on the map.", kingdom_txt)
  })
  
  # Auto-sync: picking a specific category in any of the four "Select ... for
  # Detail" dropdowns further down this tab switches the map's "Color map by"
  # field to match, so the map immediately narrows to that one category
  # without the person also having to flip the selector above by hand.
  observeEvent(input$habitus_pick, {
    if (!is.null(input$habitus_pick) && input$habitus_pick != "All") {
      updateSelectInput(session, "status_map_var", selected = "habitus")
    }
  }, ignoreInit = TRUE)
  observeEvent(input$iucn_pick, {
    if (!is.null(input$iucn_pick) && input$iucn_pick != "All") {
      updateSelectInput(session, "status_map_var", selected = "iucn_status")
    }
  }, ignoreInit = TRUE)
  observeEvent(input$cites_pick, {
    if (!is.null(input$cites_pick) && input$cites_pick != "All") {
      updateSelectInput(session, "status_map_var", selected = "cites_status")
    }
  }, ignoreInit = TRUE)
  observeEvent(input$indo_pick, {
    if (!is.null(input$indo_pick) && input$indo_pick != "All") {
      updateSelectInput(session, "status_map_var", selected = "indo_protect")
    }
  }, ignoreInit = TRUE)
  
  # ── Habitus (plant growth habitus) ──────────────────────────────────────
  observe({
    df <- status_filtered() %>% filter(taxon_group == "Plantae")
    updateSelectizeInput(session, "habitus_pick", choices = c("All", get_choices(df, "habitus")),
                         selected = "All", server = TRUE)
  })
  
  output$habitus_donut <- renderPlotly({
    df <- status_filtered() %>% filter(taxon_group == "Plantae")
    validate(need(nrow(df) > 0, "No plant observations for the current filters."))
    agg <- df %>% count(habitus, sort = TRUE)
    full_colors <- assign_status_colors(agg$habitus, habitus_colors)
    cols <- full_colors[agg$habitus]
    plot_ly(agg, labels = ~habitus, values = ~n, type = "pie", hole = 0.55,
            marker = list(colors = unname(cols), line = list(color = "#fff", width = 2)),
            textinfo = "percent", textposition = "inside", insidetextorientation = "radial",
            hoverinfo = "label+value+percent") %>%
      layout(showlegend = TRUE, font = list(family = "Inter"),
             legend = list(font = list(size = 10), orientation = "v"))
  })
  
  output$habitus_summary <- renderUI({
    sel    <- input$habitus_pick
    df_all <- status_filtered() %>% filter(taxon_group == "Plantae")
    total_obs <- nrow(df_all)
    total_sp  <- n_distinct(df_all$species_id[!is.na(df_all$species_id)])
    
    if (is.null(sel) || sel == "All") {
      return(tags$p(class = "value-note mt-2",
                    "Select a Habitus category from the dropdown above to see the number of ",
                    "observations, number of species, and their percentage of the total plant ",
                    "observations (based on the currently active filters)."))
    }
    
    sub   <- df_all %>% filter(habitus == sel)
    n_obs <- nrow(sub)
    n_sp  <- n_distinct(sub$species_id[!is.na(sub$species_id)])
    pct_obs <- if (total_obs > 0) round(100 * n_obs / total_obs, 1) else 0
    pct_sp  <- if (total_sp  > 0) round(100 * n_sp  / total_sp,  1) else 0
    
    sp_list <- sub %>%
      filter(!is.na(species_id)) %>%
      group_by(species_id) %>%
      summarise(Observations = n(), display_name = dplyr::first(display_name), .groups = "drop") %>%
      arrange(desc(Observations))
    
    tagList(
      fluidRow(class = "mt-2",
               column(6, kpi_card("\U0001F4CB", scales::comma(n_obs),
                                  paste0(pct_obs, "% of Plant Observations"), forest_green)),
               column(6, kpi_card("\U0001F33F", scales::comma(n_sp),
                                  paste0(pct_sp, "% of Plant Species"), accent_gold))
      ),
      if (nrow(sp_list) > 0) {
        tagList(
          tags$p(class = "value-note mt-3 mb-1",
                 tags$strong(paste0("\U0001F343 List of ", nrow(sp_list), " Species with Habitus \"", sel, "\":"))),
          tags$div(style = "max-height:260px; overflow-y:auto; padding-right:4px;",
                   tags$ol(class = "value-note", style = "padding-left:1.8rem; margin-bottom:0; list-style-position:outside;",
                           lapply(seq_len(nrow(sp_list)), function(i) {
                             tags$li(style = "padding-left:0.15rem;",
                                     tags$em(sp_list$display_name[i]), " \u2014 ",
                                     scales::comma(sp_list$Observations[i]), " obs")
                           })
                   )
          )
        )
      } else {
        tags$p(class = "value-note mt-3",
               "No species-level identifications for this habitus category in the current filters.")
      }
    )
  })
  
  # ── Conservation Status (IUCN Red List) ──────────────────────────────────
  observe({
    df <- status_filtered()
    updateSelectizeInput(session, "iucn_pick", choices = c("All", get_choices(df, "iucn_status")),
                         selected = "All", server = TRUE)
  })
  
  output$iucn_donut <- renderPlotly({
    df <- status_filtered()
    validate(need(nrow(df) > 0, "No data for the current filters."))
    agg <- df %>% count(iucn_status, sort = TRUE)
    full_colors <- assign_status_colors(agg$iucn_status, iucn_colors)
    cols <- full_colors[agg$iucn_status]
    plot_ly(agg, labels = ~iucn_status, values = ~n, type = "pie", hole = 0.55,
            marker = list(colors = unname(cols), line = list(color = "#fff", width = 2)),
            textinfo = "percent", textposition = "inside", insidetextorientation = "radial",
            hoverinfo = "label+value+percent") %>%
      layout(showlegend = TRUE, font = list(family = "Inter"),
             legend = list(font = list(size = 10), orientation = "v"))
  })
  
  output$iucn_summary <- renderUI({
    sel    <- input$iucn_pick
    df_all <- status_filtered()
    total_obs <- nrow(df_all)
    total_sp  <- n_distinct(df_all$species_id[!is.na(df_all$species_id)])
    
    if (is.null(sel) || sel == "All") {
      return(tags$p(class = "value-note mt-2",
                    "Select an IUCN Status category from the dropdown above (e.g. \"LC\" or \"NE\") ",
                    "to see the number of observations, number of species, and their percentage of ",
                    "the total observations (based on the currently active filters)."))
    }
    
    sub   <- df_all %>% filter(iucn_status == sel)
    n_obs <- nrow(sub)
    n_sp  <- n_distinct(sub$species_id[!is.na(sub$species_id)])
    pct_obs   <- if (total_obs > 0) round(100 * n_obs / total_obs, 1) else 0
    pct_sp    <- if (total_sp  > 0) round(100 * n_sp  / total_sp,  1) else 0
    label_txt <- if (sel %in% names(iucn_labels)) iucn_labels[[sel]] else sel
    desc_txt  <- if (sel %in% names(iucn_descriptions)) iucn_descriptions[[sel]] else NULL
    
    sp_list <- sub %>%
      filter(!is.na(species_id)) %>%
      group_by(species_id) %>%
      summarise(Observations = n(), display_name = dplyr::first(display_name), .groups = "drop") %>%
      arrange(desc(Observations))
    
    tagList(
      tags$p(class = "value-note mb-1", tags$strong(label_txt)),
      if (!is.null(desc_txt)) tags$p(class = "value-note mb-2 fst-italic", desc_txt),
      fluidRow(
               column(6, kpi_card("\U0001F4CB", scales::comma(n_obs),
                                  paste0(pct_obs, "% of Total Observations"), forest_green)),
               column(6, kpi_card("\U0001F98B", scales::comma(n_sp),
                                  paste0(pct_sp, "% of Total Species"), accent_gold))
      ),
      if (nrow(sp_list) > 0) {
        tagList(
          tags$p(class = "value-note mt-3 mb-1",
                 tags$strong(paste0("\U0001F6E1\uFE0F List of ", nrow(sp_list), " Species with Status \"", sel, "\":"))),
          tags$div(style = "max-height:260px; overflow-y:auto; padding-right:4px;",
                   tags$ol(class = "value-note", style = "padding-left:1.8rem; margin-bottom:0; list-style-position:outside;",
                           lapply(seq_len(nrow(sp_list)), function(i) {
                             tags$li(style = "padding-left:0.15rem;",
                                     tags$em(sp_list$display_name[i]), " \u2014 ",
                                     scales::comma(sp_list$Observations[i]), " obs")
                           })
                   )
          )
        )
      } else {
        tags$p(class = "value-note mt-3",
               "No species-level identifications for this status in the current filters.")
      }
    )
  })
  
  # ── CITES Appendix ────────────────────────────────────────────────────────
  observe({
    df <- status_filtered()
    updateSelectizeInput(session, "cites_pick", choices = c("All", get_choices(df, "cites_status")),
                         selected = "All", server = TRUE)
  })
  
  output$cites_donut <- renderPlotly({
    df <- status_filtered()
    validate(need(nrow(df) > 0, "No data for the current filters."))
    agg <- df %>% count(cites_status, sort = TRUE)
    full_colors <- assign_status_colors(agg$cites_status, cites_colors)
    cols <- full_colors[agg$cites_status]
    plot_ly(agg, labels = ~cites_status, values = ~n, type = "pie", hole = 0.55,
            marker = list(colors = unname(cols), line = list(color = "#fff", width = 2)),
            textinfo = "percent", textposition = "inside", insidetextorientation = "radial",
            hoverinfo = "label+value+percent") %>%
      layout(showlegend = TRUE, font = list(family = "Inter"),
             legend = list(font = list(size = 10), orientation = "v"))
  })
  
  output$cites_summary <- renderUI({
    sel    <- input$cites_pick
    df_all <- status_filtered()
    total_obs <- nrow(df_all)
    total_sp  <- n_distinct(df_all$species_id[!is.na(df_all$species_id)])
    
    if (is.null(sel) || sel == "All") {
      return(tags$p(class = "value-note mt-2",
                    "Select a CITES Appendix category from the dropdown above (e.g. \"Appendix II\") ",
                    "to see the number of observations, number of species, and their percentage of ",
                    "the total observations (based on the currently active filters)."))
    }
    
    sub   <- df_all %>% filter(cites_status == sel)
    n_obs <- nrow(sub)
    n_sp  <- n_distinct(sub$species_id[!is.na(sub$species_id)])
    pct_obs <- if (total_obs > 0) round(100 * n_obs / total_obs, 1) else 0
    pct_sp  <- if (total_sp  > 0) round(100 * n_sp  / total_sp,  1) else 0
    
    sp_list <- sub %>%
      filter(!is.na(species_id)) %>%
      group_by(species_id) %>%
      summarise(Observations = n(), display_name = dplyr::first(display_name), .groups = "drop") %>%
      arrange(desc(Observations))
    
    tagList(
      fluidRow(class = "mt-2",
               column(6, kpi_card("\U0001F4CB", scales::comma(n_obs),
                                  paste0(pct_obs, "% of Total Observations"), forest_green)),
               column(6, kpi_card("\U0001F98B", scales::comma(n_sp),
                                  paste0(pct_sp, "% of Total Species"), accent_gold))
      ),
      if (nrow(sp_list) > 0) {
        tagList(
          tags$p(class = "value-note mt-3 mb-1",
                 tags$strong(paste0("\U0001F4DC List of ", nrow(sp_list), " Species with CITES \"", sel, "\":"))),
          tags$div(style = "max-height:260px; overflow-y:auto; padding-right:4px;",
                   tags$ol(class = "value-note", style = "padding-left:1.8rem; margin-bottom:0; list-style-position:outside;",
                           lapply(seq_len(nrow(sp_list)), function(i) {
                             tags$li(style = "padding-left:0.15rem;",
                                     tags$em(sp_list$display_name[i]), " \u2014 ",
                                     scales::comma(sp_list$Observations[i]), " obs")
                           })
                   )
          )
        )
      } else {
        tags$p(class = "value-note mt-3",
               "No species-level identifications for this CITES category in the current filters.")
      }
    )
  })
  
  # ── Indonesian Protection Status ─────────────────────────────────────────
  observe({
    df <- status_filtered()
    updateSelectizeInput(session, "indo_pick", choices = c("All", get_choices(df, "indo_protect")),
                         selected = "All", server = TRUE)
  })
  
  output$indo_donut <- renderPlotly({
    df <- status_filtered()
    validate(need(nrow(df) > 0, "No data for the current filters."))
    agg <- df %>% count(indo_protect, sort = TRUE)
    full_colors <- assign_status_colors(agg$indo_protect, indo_protect_colors)
    cols <- full_colors[agg$indo_protect]
    plot_ly(agg, labels = ~indo_protect, values = ~n, type = "pie", hole = 0.55,
            marker = list(colors = unname(cols), line = list(color = "#fff", width = 2)),
            textinfo = "percent", textposition = "inside", insidetextorientation = "radial",
            hoverinfo = "label+value+percent") %>%
      layout(showlegend = TRUE, font = list(family = "Inter"),
             legend = list(font = list(size = 10), orientation = "v"))
  })
  
  output$indo_summary <- renderUI({
    sel    <- input$indo_pick
    df_all <- status_filtered()
    total_obs <- nrow(df_all)
    total_sp  <- n_distinct(df_all$species_id[!is.na(df_all$species_id)])
    
    if (is.null(sel) || sel == "All") {
      return(tags$p(class = "value-note mt-2",
                    "Select an Indonesian Protection Status category from the dropdown above to see ",
                    "the number of observations, number of species, and their percentage of the total ",
                    "observations (based on the currently active filters)."))
    }
    
    sub   <- df_all %>% filter(indo_protect == sel)
    n_obs <- nrow(sub)
    n_sp  <- n_distinct(sub$species_id[!is.na(sub$species_id)])
    pct_obs <- if (total_obs > 0) round(100 * n_obs / total_obs, 1) else 0
    pct_sp  <- if (total_sp  > 0) round(100 * n_sp  / total_sp,  1) else 0
    
    sp_list <- sub %>%
      filter(!is.na(species_id)) %>%
      group_by(species_id) %>%
      summarise(Observations = n(), display_name = dplyr::first(display_name), .groups = "drop") %>%
      arrange(desc(Observations))
    
    tagList(
      fluidRow(class = "mt-2",
               column(6, kpi_card("\U0001F4CB", scales::comma(n_obs),
                                  paste0(pct_obs, "% of Total Observations"), forest_green)),
               column(6, kpi_card("\U0001F98B", scales::comma(n_sp),
                                  paste0(pct_sp, "% of Total Species"), accent_gold))
      ),
      if (nrow(sp_list) > 0) {
        tagList(
          tags$p(class = "value-note mt-3 mb-1",
                 tags$strong(paste0("\U0001F1EE\U0001F1E9 List of ", nrow(sp_list), " Species with Status \"", sel, "\":"))),
          tags$div(style = "max-height:260px; overflow-y:auto; padding-right:4px;",
                   tags$ol(class = "value-note", style = "padding-left:1.8rem; margin-bottom:0; list-style-position:outside;",
                           lapply(seq_len(nrow(sp_list)), function(i) {
                             tags$li(style = "padding-left:0.15rem;",
                                     tags$em(sp_list$display_name[i]), " \u2014 ",
                                     scales::comma(sp_list$Observations[i]), " obs")
                           })
                   )
          )
        )
      } else {
        tags$p(class = "value-note mt-3",
               "No species-level identifications for this protection status category in the current filters.")
      }
    )
  })
  
  # ── Trends ────────────────────────────────────────────────────────────────
  # trend_filtered() layers the Trends tab's own Zone picker on top of the
  # global sidebar filters, so all four charts below stay in sync with it.
  trend_filtered <- reactive({
    df <- filtered()
    if (!is.null(input$trend_zone) && input$trend_zone != "All") df <- df %>% filter(zone == input$trend_zone)
    df
  })
  
  output$yearly_bar <- renderPlotly({
    df <- trend_filtered() %>% count(yr)
    plot_ly(df, x = ~factor(yr), y = ~n, type = "bar", marker = list(color = forest_green)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Observations"), font = list(family = "Inter"))
  })
  
  output$seasonality_bar <- renderPlotly({
    df <- trend_filtered() %>% count(mo_label)
    plot_ly(df, x = ~mo_label, y = ~n, type = "bar", marker = list(color = accent_gold)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Observations"), font = list(family = "Inter"))
  })
  
  output$weekday_bar <- renderPlotly({
    df <- trend_filtered() %>% count(wd_label)
    plot_ly(df, x = ~wd_label, y = ~n, type = "bar", marker = list(color = earthy_light)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Observations"), font = list(family = "Inter"))
  })
  
  output$cumulative_area <- renderPlotly({
    df <- trend_filtered() %>% count(observed_on) %>% arrange(observed_on) %>%
      mutate(cumulative = cumsum(n))
    plot_ly(df, x = ~observed_on, y = ~cumulative, type = "scatter", mode = "lines",
            fill = "tozeroy", line = list(color = forest_green), fillcolor = "rgba(27,67,50,0.15)") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Cumulative Observations"), font = list(family = "Inter"))
  })
  
  # ── Contributors & quality ──────────────────────────────────────────────
  output$contributor_bar <- renderPlotly({
    df <- filtered() %>% count(observer, sort = TRUE) %>% slice_head(n = 15) %>% arrange(n)
    plot_ly(df, x = ~n, y = ~factor(observer, levels = observer), type = "bar", orientation = "h",
            marker = list(color = mid_green)) %>%
      layout(xaxis = list(title = "Observations"), yaxis = list(title = ""), font = list(family = "Inter"))
  })
  
  output$grade_donut <- renderPlotly({
    df <- filtered() %>% count(grade_label)
    plot_ly(df, labels = ~grade_label, values = ~n, type = "pie", hole = 0.55,
            marker = list(colors = unname(grade_colors[df$grade_label]), line = list(color = "#fff", width = 2)),
            textinfo = "label+percent") %>%
      layout(showlegend = FALSE, font = list(family = "Inter"))
  })
  
  output$contributor_table <- renderDT({
    df <- filtered() %>%
      group_by(observer) %>%
      summarise(
        Observations   = n(),
        Species        = n_distinct(species_id[!is.na(species_id)]),
        First_Observation = min(observed_on),
        Last_Observation  = max(observed_on),
        .groups = "drop"
      ) %>%
      arrange(desc(Observations)) %>%
      rename(Observer = observer)
    datatable(df, options = list(pageLength = 10, scrollX = TRUE, dom = "ftip",
                                 language = list(search = "Search:", lengthMenu = "Show _MENU_ rows")), rownames = FALSE)
  })
  
  # ── Download filtered data ─────────────────────────────────────────────
  output$dl_filtered <- downloadHandler(
    filename = function() paste0("hppb_filtered_observations_", Sys.Date(), ".csv"),
    content  = function(file) {
      write_csv(filtered() %>% select(-any_of(c("display_name"))), file)
    }
  )
}

# ==============================================================================
shinyApp(ui, server)
