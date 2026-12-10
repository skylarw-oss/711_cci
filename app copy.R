# Community Capitals Index - Shiny app (multi-state)

library(shiny)
library(leaflet)
library(maps)
library(ggplot2)
library(ggrepel)
library(DT)        # searchable, sortable results table with download buttons (County Lookup)

# Setup: capitals, variables (the same for every state)

capital_info <- data.frame(
  capital = c("Financial",
              "Built",
              "Political",
              "Social",
              "Natural",
              "Human",
              "Cultural"),
  method = rep("PCA", 7),
  description = c(
    "Money and financial resources available in the community for investment, savings, and local government.",
    "Physical infrastructure like housing, public services, broadband, hospitals, and businesses.",
    "Ability of a community to access power, influence decisions, and participate in civic life.",
    "Networks, trust, and connections between people and organizations in the community.",
    "Environmental resources and amenities such as land, water, farmland, and conservation areas.",
    "Skills, education, and health of the people living in the community.",
    "Traditions, arts, heritage, and the ways people understand the world."
  ),
  stringsAsFactors = FALSE
)

# methodology notes (shown on cover page)
capital_info$notes <- c(
  "First principal component (following Schmitt). Variables are per household and log-transformed where skewed; poverty and SNAP are reverse-coded so a higher score means more capital.",
  "First principal component. Concept draft says EFA/CFA, but many states have few counties, so we use PCA for now. Variables are per household and log-transformed where skewed; no internet, highway proximity, and no vehicle are reverse-coded.",
  "First principal component. Turnout is adjusted for small counties (see data warnings); contribution variables are per household and log-transformed.",
  "First principal component of all Social variables in the variable list. Nonprofits per 1,000 people is log(1 + x) transformed.",
  "First principal component of all Natural variables in the variable list (land, water, and soil). Air quality is left out because EPA monitors cover only about 30% of counties, mostly larger ones. Missing values (mainly soil-survey gaps) are filled with the state median. Farmland share is capped at 100%; crop sales per acre is log(1 + x) transformed; soil erodibility is reverse-coded.",
  "First principal component of all Human variables in the variable list. Dropout and uninsured rates (both versions) are reverse-coded so a higher score means more capital.",
  "First principal component of all Cultural variables in the variable list. Museums and performing arts per 10,000 people are log(1 + x) transformed."
)

var_info <- data.frame(
  capital = c(rep("Financial", 4),
              rep("Built", 9),
              rep("Political", 3)),
  variable = c(
    # Financial
    "Median Household Income (log)",
    "People in Poverty per Household (log)",
    "SNAP Recipients per Household (log)",
    "Bank Deposits per Household (log)",
    
    # Built
    "% Population Within 1 Mile of a Public School",
    "% Population Within 1 Mile of a Park",
    "% Households With a Smartphone",
    "% Households With No Internet Access",
    "% Open Space",
    "% Population Within 150 m of a Highway",
    "Hospitals per Household (log)",
    "Public Transit Stops per Household (log)",
    "Workers With No Vehicle per Household (log)",
    
    # Political
    "Voter Turnout (%)",
    "Political Contributions per Household (log)",
    "Average Political Contribution ($, log)"
  ),
  source = c(
    # Financial 
    "2024 Census ACS 5-Year Estimates (ACSST5Y2024)",
    "Small Area Income and Poverty Estimates (SAIPE)",
    "County SNAP participation 2024; Census ACS households",
    "County Bank Deposits for the year ending 6/30/2025 (FDIC Summary of Deposits); Census ACS households",
    
    # Built 
    "2020 Percent of Children Aged 5-17 Living Within 1 Mile of a Public School (CDC)",
    "2020 Percent of People Living Within 1 Mile of a Park (CDC)",
    "2022 Number of Households With a Smartphone (CDC)",
    "2022 Number of Households With No Internet Access (CDC)",
    "2021 Percent of Land Used for Development - Open Space (CDC)",
    "2020 Percent of Population Living Within 150 meters of a Highway (CDC)",
    "2020 Number of Hospitals (CDC); Census ACS Households",
    "BTS National Transit Map stops (NTAD) 2024; Census ACS Households",
    "Census ACS 2024 (B08014); Census ACS Households",
    
    # Political 
    "2024 Presidential Election Returns (MIT Election Lab); Census ACS 2024 CVAP (B29001); adjusted, see data warnings",
    "2024 FEC Campaign Finance Data; Census ACS Households",
    "2024 FEC Campaign Finance Data; Census ACS Households"
  ),
  stringsAsFactors = FALSE
)

# Definitions for Financial, Built, and Political variables (the other four capitals are defined in cc_var_info below)
var_info$definition <- ""
var_info$definition[match(c(
  "Median Household Income (log)",
  "People in Poverty per Household (log)",
  "SNAP Recipients per Household (log)",
  "Bank Deposits per Household (log)",
  "% Population Within 1 Mile of a Public School",
  "% Population Within 1 Mile of a Park",
  "% Households With a Smartphone",
  "% Households With No Internet Access",
  "% Open Space",
  "% Population Within 150 m of a Highway",
  "Hospitals per Household (log)",
  "Public Transit Stops per Household (log)",
  "Workers With No Vehicle per Household (log)",
  "Voter Turnout (%)",
  "Political Contributions per Household (log)",
  "Average Political Contribution ($, log)"
), var_info$variable)] <- c(
  "log(median household income)",
  "log(people below poverty / households); reverse-coded",
  "log(SNAP recipients / households); reverse-coded",
  "log(bank deposits in dollars / households)",
  "Share of the population within 1 mile of a public school",
  "Share of the population within 1 mile of a park",
  "Households with a smartphone / households (estimated where the survey count exceeded households)",
  "Households with no internet access / households; reverse-coded",
  "Share of county area that is open space (estimated for Alaska, Hawaii, and Oglala Lakota)",
  "Share of the population within 150 m of a highway; reverse-coded",
  "log(hospitals / households)",
  "log(bus + subway + tram/light rail + rail stops / households)",
  "log(workers in households with no vehicle / households); reverse-coded",
  "Presidential votes / citizen voting-age population. Adjusted: eligible-voter counts inflated by prisons/bases/colleges are recomputed from households, and small counties are smoothed toward the state average. Capped at 100.",
  "log(number of contributions / households)",
  "log(1 + average dollars per contribution)"
)

# Social, Natural, Human, and Cultural variables: generated from variable_list.xlsx.
# Every row the workbook assigns to one of these capitals is a PCA variable for that capital.
#   variable = name shown in the app    col = column in the merged CSV    short = biplot arrow label
#   transform "log1p" = log(1 + x);  cap100 = cap at 100;  reverse = lower is better (flipped before PCA);
#   count = blank means 0 (no monitor / no reported days) instead of the state median
# A row whose column is not in the merged CSV is skipped automatically (with a console message).
v <- function(capital, variable, col, short, source, definition,
              transform = "none", cap100 = FALSE, reverse = FALSE, count = FALSE) {
  data.frame(capital = capital, variable = variable, col = col, short = short, source = source,
             definition = definition, transform = transform, cap100 = cap100, reverse = reverse,
             count = count, stringsAsFactors = FALSE)
}
cc_var_info <- do.call(rbind, list(
  v("Social", "Homeownership rate", "homeown", "Homeownership",
    "Census ACS 2024",
    "Owner-occupied / all occupied housing units"),
  v("Social", "Share born in state of residence", "native_state", "Born in state",
    "Census ACS 2024",
    "Residents born in their current state / total population"),
  v("Social", "Share of households in home since before 2000", "longterm_res", "Long-term residents",
    "Census ACS 2024",
    "Households that moved in before 2000 / all households"),
  v("Social", "Share family households", "family_hh", "Family households",
    "Census ACS 2024",
    "Family households / all households"),
  v("Social", "Membership associations per 1,000 people", "associations_per1k", "Associations",
    "Census County Business Patterns 2023",
    "Establishments in NAICS 813110, 813410, 813910, 813920, 813930, 713910, 713940, 713950, 711211 / population x 1,000"),
  v("Social", "Nonprofits per 1,000 people", "nonprofits_per1k", "Nonprofits",
    "IRS Exempt Organizations Business Master File; Census ZCTA-county file 2020",
    "IRS-registered nonprofits (assigned to counties by ZIP code) / population x 1,000; log(1 + x) applied in the app", transform = "log1p"),
  v("Social", "Average household size", "hh_size", "Household size",
    "Census ACS",
    "Household population / occupied households (published to 2 decimals)"),
  v("Natural", "Share of area that is water", "water_share", "Water area",
    "Census county area 2024",
    "Water area / (land + water area)"),
  v("Natural", "Farmland as share of land area", "farm_land_share", "Farmland",
    "USDA NASS Census of Agriculture 2022; Census county area 2024",
    "Farm acres / county land acres; capped at 100% in the app", cap100 = TRUE),
  v("Natural", "Crop sales per farm acre", "crop_sales_per_acre", "Crop sales",
    "USDA NASS Census of Agriculture 2022",
    "Crop sales / farm acres; log(1 + x) applied in the app", transform = "log1p"),
  v("Natural", "Soil organic carbon, top 30 cm (kg/m2)", "soil_soc_0_30_kgm2", "SOC 0-30 cm",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Soil organic carbon in the top 30 cm, area-weighted over all mapped soils in the county"),
  v("Natural", "Share of soils that are prime farmland", "soil_prime_share", "Prime soils",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres of map units where all areas are prime farmland / surveyed acres"),
  v("Natural", "Soil organic carbon, top 100 cm (kg/m2)", "soil_soc_0_100_kgm2", "SOC 0-100 cm",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Soil organic carbon in the top 100 cm, area-weighted over mapped soils (same method as the 0\u201330 cm field)"),
  v("Natural", "Soil erodibility (K factor, whole soil)", "soil_kw_surface", "Erodibility",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Area-weighted surface-layer Kw (whole-soil K factor); reverse-coded", reverse = TRUE),
  v("Natural", "Soil loss tolerance (T factor)", "soil_t_factor", "Soil T factor",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Area-weighted T factor (1\u20135)"),
  v("Natural", "Share of soils that are prime farmland (including conditional)", "soil_prime_cond_share", "Prime (incl. cond.)",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres of all prime farmland classes, including 'prime if\u2026' classes / surveyed acres"),
  v("Natural", "Share of soils that are farmland of statewide importance", "soil_statewide_share", "Statewide import.",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres classed as farmland of statewide importance / surveyed acres; each state sets its own criteria, so compare across states with caution"),
  v("Natural", "Share of soils in land capability class I\u2013II", "soil_capI_II_share", "Capability I-II",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres in land capability class I or II / surveyed acres (irrigated vs non-irrigated class not documented)"),
  v("Human", "Share with bachelor's degree or higher", "bach_plus", "Bachelor's+",
    "Census ACS 2024",
    "Adults 25+ with a bachelor's or higher / adults 25+"),
  v("Human", "Share with high school diploma or higher", "hs_or_higher", "HS or higher",
    "Census ACS 2024",
    "Adults 25+ with a high school diploma or higher / adults 25+"),
  v("Human", "Labor force participation rate", "lfp", "Labor force part.",
    "Census ACS 2024",
    "In labor force / population 16+"),
  v("Human", "Share of civilian labor force employed", "employed", "Employed",
    "Census ACS 2024",
    "Employed / civilian labor force"),
  v("Human", "Share of population aged 18-64", "pop_18_64", "Age 18-64",
    "Census ACS 2024",
    "Population aged 18-64 / total population"),
  v("Human", "Share of 16-19 year olds who dropped out", "dropout_16_19", "Dropout 16-19",
    "Census ACS 2024",
    "Teens 16-19 not enrolled and without a diploma / teens 16-19; reverse-coded", reverse = TRUE),
  v("Human", "Share uninsured", "uninsured", "Uninsured",
    "Census ACS 2024",
    "People without health insurance / civilian noninstitutionalized population; reverse-coded", reverse = TRUE),
  v("Human", "Share with high school diploma only", "hs_only", "HS only",
    "Census ACS",
    "Adults 25+ whose highest level is a high school diploma/GED / adults 25+"),
  v("Human", "Share uninsured, ages 18-64", "uninsured_18_64", "Uninsured 18-64",
    "Census ACS",
    "People 18\u201364 without health insurance / civilian noninstitutionalized population 18\u201364; reverse-coded", reverse = TRUE),
  v("Cultural", "Racial/ethnic fractionalization", "ethnic_frac", "Fractionalization",
    "Census ACS 2024",
    "1 - sum of squared shares across 8 race/ethnicity groups"),
  v("Cultural", "Share international", "foreign_born", "International",
    "Census ACS 2024",
    "International residents / total population"),
  v("Cultural", "Share of workers in arts, design, entertainment & media", "arts_workers", "Arts workers",
    "Census ACS 2024",
    "Arts, design, entertainment, sports & media workers / employed civilians 16+"),
  v("Cultural", "Share of workers in management, business, science & arts", "creative_occ", "Mgmt/sci/arts workers",
    "Census ACS 2024",
    "Management, business, science & arts workers / employed civilians 16+"),
  v("Cultural", "Museums & historical sites per 10,000 people", "museums_per10k", "Museums",
    "Census County Business Patterns 2023",
    "Establishments in NAICS 712110 (museums) + 712120 (historical sites) / population x 10,000; log(1 + x) applied in the app", transform = "log1p"),
  v("Cultural", "Performing arts companies & independent artists per 10,000 people", "perf_arts_per10k", "Performing arts",
    "Census County Business Patterns 2023",
    "Establishments in NAICS 711110, 711130 (theater, music groups) + 711510 (independent artists) / population x 10,000; log(1 + x) applied in the app", transform = "log1p"),
  v("Cultural", "Share minority", "minority_share", "Minority share",
    "Census ACS",
    "1 - (non-Hispanic white / total population)"),
  v("Cultural", "Share with limited English", "limited_english", "Limited English",
    "Census ACS",
    "Limited-English Households / Total # of Households")
))
var_info <- rbind(var_info, cc_var_info[, names(var_info)])


# Data files

# The app looks for each CSV in these places, in order. Add your own folder if needed.
find_file <- function(name) {
  Filter(file.exists, c(name,                                  # working directory / app folder
                        file.path("~/Desktop/STAT 711", name),
                        file.path("~/Desktop", name),
                        file.path("~/Downloads", name)))[1]
}

# One merged CSV with every county and all seven capitals' variables
# (big2_fixed.csv joined to county_capitals_2024.csv on County; one row per county)
data_file <- find_file("big2_county_capitals_merged.csv")
if (is.na(data_file)) {
  stop("Can't find big2_county_capitals_merged.csv. Working directory is: ", getwd(),
       "\nPut the CSV there, or add its folder to find_file().")
}

# quote = "\"" matters: names like O'Brien and Prince George's contain apostrophes,
# which read.csv would otherwise treat as the start of a quoted string.
read_big <- function(f) {
  read.csv(f, check.names = FALSE, stringsAsFactors = FALSE,
           quote = "\"", encoding = "UTF-8", na.strings = c("NA", "", "-"),
           colClasses = c(fips = "character", GEOID = "character"))   # keep leading zeros
}
big <- read_big(data_file)

# App variable name -> column name in the merged CSV (Financial, Built, Political)
col_map <- c(
  # Financial
  "Median Household Income (log)"                     = "log_median_hh_income",
  "People in Poverty per Household (log)"             = "log_in_poverty_per_hh",
  "SNAP Recipients per Household (log)"               = "log_snappop_per_hh",
  "Bank Deposits per Household (log)"                 = "log_deposits_per_hh",
  # Built
  "% Population Within 1 Mile of a Public School"     = "pct_1_mi_to_public_school",
  "% Population Within 1 Mile of a Park"              = "pct_1_mi_to_park",
  "% Households With a Smartphone"                    = "pct_hh_with_smartphone",
  "% Households With No Internet Access"              = "pct_hh_no_internet_access",
  "% Open Space"                                      = "pct_open_space",
  "% Population Within 150 m of a Highway"            = "pct_within_150m_of_a_hw",
  "Hospitals per Household (log)"                     = "log_hospitals_per_hh",
  "Public Transit Stops per Household (log)"          = "log_transit_per_hh",
  "Workers With No Vehicle per Household (log)"       = "log_no_vehicle_per_hh",
  # Political
  "Voter Turnout (%)"                                 = "voter_turnout_pct",
  "Political Contributions per Household (log)"       = "log_contribs_per_hh",
  "Average Political Contribution ($, log)"           = "log_avg_contrib"
)

# Variables where a HIGHER value means LESS capital. They are flipped (multiplied by -1)
# before the PCA so that a higher capital score always means more capital.
reverse_vars <- c("People in Poverty per Household (log)",
                  "SNAP Recipients per Household (log)",
                  "% Households With No Internet Access",
                  "% Population Within 150 m of a Highway",
                  "Workers With No Vehicle per Household (log)")
# plus every lower-is-better variable in the Social/Natural/Human/Cultural list
reverse_vars <- c(reverse_vars, cc_var_info$variable[cc_var_info$reverse])

# Short names for the biplot arrows (reversed variables get a note). Other variables are shortened automatically.
short_names <- c(
  "Median Household Income (log)"                 = "Income",
  "People in Poverty per Household (log)"         = "Poverty",
  "SNAP Recipients per Household (log)"           = "SNAP",
  "Bank Deposits per Household (log)"             = "Bank deposits",
  "% Population Within 1 Mile of a Public School" = "School within 1 mi",
  "% Population Within 1 Mile of a Park"          = "Park within 1 mi",
  "% Households With a Smartphone"                = "Smartphone",
  "% Households With No Internet Access"          = "No internet",
  "% Open Space"                                  = "Open space",
  "% Population Within 150 m of a Highway"        = "Near highway",
  "Hospitals per Household (log)"                 = "Hospitals",
  "Public Transit Stops per Household (log)"      = "Transit stops",
  "Workers With No Vehicle per Household (log)"   = "No vehicle",
  "Voter Turnout (%)"                             = "Voter turnout",
  "Political Contributions per Household (log)"   = "Contributions",
  "Average Political Contribution ($, log)"       = "Avg. contribution"
)
short_names <- c(short_names, setNames(cc_var_info$short, cc_var_info$variable))
short_label <- function(v) {
  s <- ifelse(v %in% names(short_names), unname(short_names[v]), strtrim(v, 26))
  ifelse(v %in% reverse_vars, paste0(s, " (reversed)"), s)
}

# Social, Natural, Human, and Cultural capitals come from the capitals half of the same merged CSV.
# NOTE: those share columns were rescaled to 0-100 (percent) before the merge, to match big2.

# App variable name -> column name in the merged CSV (Social, Natural, Human, Cultural)
# Skip any listed variable whose column is not in the merged CSV (it can be added to the CSV later)
absent <- setdiff(cc_var_info$col, names(big))
if (length(absent) > 0) {
  message("Skipping variables not in the data file: ", paste(absent, collapse = ", "))
  var_info    <- var_info[!var_info$variable %in% cc_var_info$variable[cc_var_info$col %in% absent], , drop = FALSE]
  cc_var_info <- cc_var_info[!cc_var_info$col %in% absent, , drop = FALSE]
}
cc_col_map <- lapply(split(cc_var_info, factor(cc_var_info$capital, levels = c("Social", "Natural", "Human", "Cultural"))),
                     function(d) setNames(d$col, d$variable))

cc_map_flat  <- setNames(unlist(cc_col_map, use.names = FALSE),
                         unlist(lapply(cc_col_map, names), use.names = FALSE))

# Value fixes set in cc_var_info: cap at 100, then log(1 + x). Variables not listed there are unchanged.
apply_tr <- function(x, v) {
  i <- match(v, cc_var_info$variable)
  if (is.na(i)) return(x)
  if (cc_var_info$cap100[i]) x <- pmin(x, 100)
  if (cc_var_info$transform[i] == "log1p") x <- log1p(x)
  x
}

real_vars_big <- names(col_map)
real_vars_cc  <- unlist(lapply(cc_col_map, names), use.names = FALSE)
real_vars     <- c(real_vars_big, real_vars_cc)

# The merged CSV has County as "Autauga County, Alabama": the state is the part after the comma
big$State <- sub("^.*, ", "", big$County)

# every variable in var_info needs a column mapping
stopifnot(setequal(names(col_map), var_info$variable[var_info$capital %in% c("Financial", "Built", "Political")]),
          setequal(real_vars_cc,  var_info$variable[!var_info$capital %in% c("Financial", "Built", "Political")]),
          all(c("County", "State", col_map, cc_map_flat, "num_households", "median_hh_income",
                "low_reliability", "data_quality_note") %in% names(big)))

for (col in col_map) big[[col]] <- suppressWarnings(as.numeric(big[[col]]))

# Count variables where a blank means "none" (no monitor, no reported days) are filled with 0.
# Every other blank is filled with the state median below.
count_vars <- cc_var_info$variable[cc_var_info$count]

# Turnout in the merged CSV is already adjusted for small counties and capped at 100 (percent, not a fraction)

# Capitals-file columns to numeric (they are already on the same 0-100 scale as big2's pct_ columns)
for (col in cc_map_flat) big[[col]] <- suppressWarnings(as.numeric(big[[col]]))

# Matching counties to the map
# County names are only unique within a state (there are 30+ "Washington" counties),
# so everything is matched on state AND county. Names are normalized first so that
# "St. Clair" = "St Clair", "DeKalb" = "De Kalb", "O'Brien" = "Obrien", and so on.
norm_name <- function(x) {
  x <- tolower(x)
  x <- iconv(x, "UTF-8", "ASCII", sub = "?")   # the CSV has a broken n-tilde in Dona Ana
  x <- gsub("\\?+", "n", x)
  x <- sub(",.*$", "", x)                      # "Dona Ana, New Mexico" -> "Dona Ana"
  x <- sub(" (county|parish|municipio|planning region|borough|census area)$", "", x)
  gsub("[^a-z]", "", x)
}

# Name shown in the app (CSV spelling, without the ", State" suffix)
clean_county <- function(x) {
  x <- sub(",.*$", "", x)
  sub("^Do[^a-zA-Z ]+a Ana", "Do\u00f1a Ana", x)
}

# Full "County, State" label with the Dona Ana spelling fixed (used by the Compare tab)
fix_label <- function(x) sub("Do[^a-zA-Z ]+a Ana", "Do\u00f1a Ana", x)

big$state_key  <- tolower(trimws(big$State))
big$county_key <- norm_name(big$County)

# Virginia independent cities that the maps package draws as their own polygons.
# The CSV calls them "Norfolk city", etc.
va_city_polys <- c("suffolk", "hampton", "newport news", "norfolk", "virginia beach")

# Setup: state and county geometry

# Connecticut: the maps package only has the old counties, but the data uses the 9 planning
# regions (2022+). ct_planning_regions.csv holds their outlines (columns region, poly, x, y);
# it is turned into a "map" object so it plugs into the same code as every other state.
ct_file <- find_file("ct_planning_regions.csv")
ct_map <- NULL
if (!is.na(ct_file)) {
  v <- read.csv(ct_file, stringsAsFactors = FALSE)
  pieces <- split(v, factor(v$poly, levels = unique(v$poly)))
  xs <- unlist(lapply(pieces, function(p) c(p$x, NA)))
  ys <- unlist(lapply(pieces, function(p) c(p$y, NA)))
  ct_map <- list(x = head(xs, -1), y = head(ys, -1),
                 range = c(range(xs, na.rm = TRUE), range(ys, na.rm = TRUE)),
                 names = paste0("connecticut,", tolower(vapply(pieces, function(p) p$region[1], ""))))
  class(ct_map) <- "map"
}

# All county polygons in the maps package. Names look like "vermont,addison",
# and multi-part counties (islands, etc.) have suffixes like "florida,okaloosa:main".
all_county_names <- map("county", plot = FALSE, fill = TRUE)$names

# Lowercase state keys. DC is not a state, and Alaska and Hawaii are not
# in this database, so they are not offered.
state_keys <- setdiff(unique(sub(",.*$", "", all_county_names)), "district of columbia")

# Build one state: county map, data, county info
build_state <- function(key) {
  if (key == "connecticut" && !is.null(ct_map)) {
    m <- ct_map                                  # planning regions instead of the old counties
  } else {
    region_names <- unique(all_county_names[startsWith(all_county_names, paste0(key, ","))])
    m <- map("county", regions = region_names, exact = TRUE, plot = FALSE, fill = TRUE)
  }
  raw <- sub("^[^,]*,", "", sub(":.*$", "", m$names))
  
  # Match each polygon to this state's rows in the big CSV (state first, then county)
  rows     <- big[big$state_key == key, , drop = FALSE]
  poly_key <- norm_name(ifelse(key == "virginia" & raw %in% va_city_polys,
                               paste(raw, "city"), raw))
  hit <- match(poly_key, rows$county_key)      # NA = polygon with no data row
  
  # Polygons with data get the CSV name; polygons without get the map's name
  m$county <- ifelse(is.na(hit), tools::toTitleCase(raw), clean_county(rows$County[hit]))
  m$label  <- ifelse(is.na(hit), NA_character_, fix_label(rows$County[hit]))   # full "County, State" (Compare tab)
  
  # One row per county that has data
  has    <- !is.na(hit)
  keep   <- !duplicated(poly_key[has])
  r_use  <- rows[hit[has][keep], , drop = FALSE]
  cty    <- clean_county(r_use$County)
  o      <- order(cty)
  cty    <- cty[o]
  r_use  <- r_use[o, , drop = FALSE]
  
  # Real data for these counties (all seven capitals come from the same merged table)
  srcs <- list(big = list(rows = r_use, map = c(col_map, cc_map_flat), counts = count_vars))
  
  # One column per variable, filled from the data below
  dat <- data.frame(county = cty)
  
  # Fill the table from the data.
  # Blank counts become 0; other blanks get the state median so PCA can run.
  # A variable that is blank for the whole state (or has no spread) can't be
  # scored, so it is marked unusable.
  unusable  <- character(0)
  n_imputed <- 0
  if (length(cty) > 0) {
    for (src in srcs) {
      for (v in names(src$map)) {
        x    <- apply_tr(src$rows[[ src$map[[v]] ]], v)
        miss <- is.na(x)
        if (all(miss)) {
          unusable <- c(unusable, v)
          dat[[v]] <- x
          next
        }
        if (v %in% src$counts) {
          x[miss] <- 0
        } else {
          x[miss]   <- median(x, na.rm = TRUE)
          n_imputed <- n_imputed + sum(miss)
        }
        dat[[v]] <- x
        if (!isTRUE(sd(x) > 0)) unusable <- c(unusable, v)
      }
    }
  }
  
  # County information for the About page (raw values, before any filling)
  fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
  # (the capitals columns are already percentages, so no x100 here)
  info <- data.frame(
    County                     = cty,
    Households                 = fmt_n(r_use[["num_households"]]),
    `Homeownership (%)`        = round(r_use[[ cc_col_map$Social[["Homeownership rate"]] ]], 1),
    `Bachelor's or higher (%)` = round(r_use[[ cc_col_map$Human[["Share with bachelor's degree or higher"]] ]], 1),
    `Uninsured (%)`            = round(r_use[[ cc_col_map$Human[["Share uninsured"]] ]], 1),
    check.names = FALSE
  )
  
  # Data-quality warnings for the app (small samples, estimated or modeled values)
  low  <- !is.na(r_use$low_reliability) & as.logical(r_use$low_reliability)
  note <- ifelse(is.na(r_use$data_quality_note), "", r_use$data_quality_note)
  flags <- data.frame(County = cty, low = low, note = note, stringsAsFactors = FALSE)
  
  list(name        = tools::toTitleCase(key),
       map         = m,
       counties    = cty,
       data        = dat,
       county_info = info,
       flags       = flags,
       unusable    = unusable,
       n_imputed   = n_imputed)
}

state_data <- lapply(state_keys, build_state)
names(state_data) <- state_keys

# Only offer states that matched at least one county in the CSV
# (Connecticut drops out only if ct_planning_regions.csv is missing: the CSV uses planning regions)
state_data    <- Filter(function(st) length(st$counties) > 0, state_data)
state_choices <- setNames(names(state_data), tools::toTitleCase(names(state_data)))

# Calculate capital scores

rescale <- function(x) {
  if (max(x) == min(x)) return(rep(50, length(x)))
  # clamp: floating-point rounding can give 100.00000000000001, which the 0-100 map palettes reject
  pmin(pmax(100 * (x - min(x)) / (max(x) - min(x)), 0), 100)
}

# First principal component of the chosen variables (used by every tab).
# "Bad" variables are flipped first so a higher score always means more capital.
# Returns the raw (not yet rescaled) score for every row, and each variable's contribution.
score_capital <- function(dat, vars) {
  dat <- dat[, vars, drop = FALSE]
  neg <- intersect(vars, reverse_vars)
  if (length(neg) > 0) dat[neg] <- -dat[neg]
  pca  <- prcomp(dat, scale. = TRUE)
  load <- pca$rotation[, 1]
  flip <- if (sum(load) < 0) -1 else 1
  load <- flip * load
  list(score   = as.numeric(as.matrix(scale(dat)) %*% load),
       contrib = abs(load) / sum(abs(load)),
       pca     = pca,      # kept so the biplot can reuse the same fit
       flip    = flip)
}

# National data for the Compare tab: every county in one table (no per-state split),
# so a single PCA can score counties on a common scale across state lines.
nat <- big
nat$label <- fix_label(big$County)
nat$low   <- !is.na(big$low_reliability) & as.logical(big$low_reliability)
nat$note  <- ifelse(is.na(big$data_quality_note), "", big$data_quality_note)

nat_dat <- data.frame(label = nat$label, stringsAsFactors = FALSE)
for (v in names(col_map)) nat_dat[[v]] <- big[[col_map[[v]]]]
for (v in names(cc_map_flat)) {
  x  <- apply_tr(big[[ cc_map_flat[[v]] ]], v)
  if (v %in% count_vars) {
    x[is.na(x)] <- 0                                                       # no monitoring = 0
  } else {
    sm <- ave(x, big$state_key, FUN = function(z) median(z, na.rm = TRUE))   # state median first
    x[is.na(x)] <- sm[is.na(x)]
  }
  nat_dat[[v]] <- x
}
nat_vars <- setdiff(names(nat_dat), "label")
for (v in nat_vars) {                          # any remaining blank gets the national median
  x <- nat_dat[[v]]
  if (!all(is.na(x))) x[is.na(x)] <- median(x, na.rm = TRUE)
  nat_dat[[v]] <- x
}
# variables that can't be scored nationally (all blank or no spread)
nat_unusable <- nat_vars[vapply(nat_vars, function(v) {
  x <- nat_dat[[v]]
  all(is.na(x)) || !isTRUE(sd(x, na.rm = TRUE) > 0)
}, logical(1))]

nat_caps <- capital_info$capital

# National map: every state's polygons (Connecticut as planning regions) in one "map" object.
nat_x      <- head(unlist(lapply(state_data, function(st) c(st$map$x, NA)), use.names = FALSE), -1)
nat_y      <- head(unlist(lapply(state_data, function(st) c(st$map$y, NA)), use.names = FALSE), -1)
nat_poly_label <- unlist(lapply(state_data, function(st) st$map$label), use.names = FALSE)
nat_poly_names <- unlist(lapply(state_data, function(st) st$map$names), use.names = FALSE)
na_pos     <- c(0L, which(is.na(nat_x)), length(nat_x) + 1L)
poly_start <- na_pos[-length(na_pos)] + 1L
poly_end   <- na_pos[-1] - 1L
# safety check: if the polygon bookkeeping doesn't line up, the Compare map is switched off
compare_map_ok <- length(poly_start) == length(nat_poly_label)
nat_map <- structure(list(x = nat_x, y = nat_y,
                          range = c(range(nat_x, na.rm = TRUE), range(nat_y, na.rm = TRUE)),
                          names = nat_poly_names), class = "map")

# A "map" object containing only the polygons in idx
sub_map <- function(idx) {
  xs <- unlist(lapply(idx, function(i) c(nat_x[poly_start[i]:poly_end[i]], NA)))
  ys <- unlist(lapply(idx, function(i) c(nat_y[poly_start[i]:poly_end[i]], NA)))
  xs <- head(xs, -1); ys <- head(ys, -1)
  structure(list(x = xs, y = ys,
                 range = c(range(xs, na.rm = TRUE), range(ys, na.rm = TRUE)),
                 names = nat_poly_names[idx]), class = "map")
}

# Home page

# Fill these in: they appear in the Home page footer
app_partner  <- "Champlain Valley Office of Economic Opportunity (CVOEO)"
app_authors  <- "Katie Chiappetta and Skylar Wong"
app_advisors <- "Stephanie Davison and Alex Lyford"
app_cite     <- "Chiappetta, K., & Wong, S."   # authors as they appear in the citation
app_year     <- "2026"
app_url      <- "[URL]"
app_contact  <- "alyford@middlebury.edu"
app_updated  <- "December 9, 2026"

# Optional: put a screenshot of the Index Explorer at www/explorer_screenshot.png
# (a "www" folder next to app.R) and it replaces the placeholder box on the Home page.
has_screenshot <- file.exists(file.path("www", "explorer_screenshot.png"))

# Example variables shown on each capital's card
capital_examples <- c(
  Financial = "Income, poverty, SNAP, bank deposits",
  Built     = "Broadband, hospitals, transit, parks",
  Political = "Voter turnout, political contributions",
  Social    = "Homeownership, long-term residents, associations, nonprofits",
  Natural   = "Water area, farmland, soil quality, soil carbon",
  Human     = "Degrees, employment, health insurance",
  Cultural  = "Diversity, arts workers, museums"
)

# One color per capital, used only on the Home page (the strip under the title and the capital list)
capital_colors <- c(Financial = "#2f6b5a", Built = "#707b86", Political = "#7b3f61",
                    Social = "#3c7aa3", Natural = "#6a8f3a", Human = "#b4544a",
                    Cultural = "#c2952f")

home_css <- "
.home { --ink: #1f2a2e; --muted: #5d6a6e; --rule: #d9dfdc; --band: #eef2ef;
        --green: #2e7d6b; --green-dark: #22604f;
        font-family: 'Public Sans', 'Helvetica Neue', Arial, sans-serif;
        max-width: 1080px; margin: 0 auto; padding: 8px 20px 48px;
        color: var(--ink); font-size: 16px; line-height: 1.6; }
.home h1, .home h2, .home h3 { font-family: inherit; color: var(--ink); }
.home h1 { font-size: 46px; font-weight: 700; line-height: 1.08; letter-spacing: -0.02em;
           margin: 0 0 20px; }
.home h2 { font-size: 24px; font-weight: 700; line-height: 1.2; letter-spacing: -0.01em;
           margin: 0 0 8px; }
.home h3 { font-size: 17px; font-weight: 600; line-height: 1.3; margin: 0 0 4px; }
.home p { margin: 0 0 10px; }
.home ul, .home ol { padding-left: 20px; margin: 0 0 10px; }
.home li { margin-bottom: 6px; }
.home a, .home a:hover { color: var(--green-dark); text-decoration: underline;
                         text-underline-offset: 3px; }
.home a:focus-visible, .home .btn:focus-visible, .home summary:focus-visible {
  outline: 2px solid var(--green); outline-offset: 3px; }
.cc-muted { color: var(--muted); font-size: 14px; }

/* Title area */
.cc-hero { display: grid; grid-template-columns: minmax(0, 1.1fr) minmax(0, 1fr);
           gap: 48px; align-items: end; padding-top: 32px; }
.cc-lead { font-size: 18px; color: #3d4a4e; max-width: 46ch; }
.cc-actions { display: flex; flex-wrap: wrap; align-items: center; gap: 8px 24px; margin-top: 22px; }
.home .btn.cc-btn { background: none; border: none; box-shadow: none; padding: 10px 0;
                    font-weight: 600; color: var(--green-dark); text-decoration: underline;
                    text-underline-offset: 3px; }
.home .btn.cc-btn:hover { color: var(--ink); }
.home .btn.cc-btn-primary { background: var(--green); color: #fff; text-decoration: none;
                            padding: 10px 20px; border-radius: 4px; }
.home .btn.cc-btn-primary:hover { background: var(--green-dark); color: #fff; }
.cc-figure { margin: 0; }
.cc-figure img { display: block; width: 100%; border: 1px solid var(--rule); }
.cc-placeholder { aspect-ratio: 4 / 3; background: var(--band); display: flex; align-items: center;
                  justify-content: center; text-align: center; padding: 24px;
                  color: var(--muted); font-size: 14px; }
.cc-figure figcaption { margin-top: 8px; color: var(--muted); font-size: 13px; }

/* The seven-capital strip */
.cc-mix { margin-top: 56px; }
.cc-mix-bar, .cc-mix-labels { display: flex; gap: 3px; }
.cc-mix-bar span { flex: 1; height: 16px; }
.cc-mix-labels span { flex: 1; margin-top: 8px; font-size: 13px; font-weight: 600; }
.home .cc-mix-note { margin: 12px 0 0; color: var(--muted); font-size: 14px; }

/* Sections: heading on the left, content on the right */
.cc-row { display: grid; grid-template-columns: 220px minmax(0, 1fr); gap: 40px;
          margin-top: 72px; }
.cc-row.cc-band { background: var(--band); padding: 36px 32px; }
.cc-row-intro { color: var(--muted); font-size: 14px; }

.cc-steps { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 28px 40px; }
.cc-step-n { display: block; font-size: 30px; font-weight: 700; line-height: 1;
             color: var(--green); margin-bottom: 10px; }

.cc-caps { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 28px 40px; }
.cc-swatch { display: inline-block; width: 12px; height: 12px; margin-right: 10px; }
.cc-cap p:last-child { margin-bottom: 0; }

.cc-pairs { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 24px 40px; }
.cc-pairs p { font-size: 15px; margin: 0; }

.cc-uses p { max-width: 62ch; }
.cc-uses h3 { margin-top: 24px; }

/* How-to guides: one line each, steps open on click */
.cc-item { border-top: 1px solid var(--rule); }
.cc-item:last-child { border-bottom: 1px solid var(--rule); }
.cc-item summary { list-style: none; cursor: pointer; padding: 14px 0;
                   display: grid; grid-template-columns: minmax(0, 1fr) auto; gap: 2px 24px; }
.cc-item summary::-webkit-details-marker { display: none; }
.cc-item-title { font-weight: 600; }
.cc-item-where { color: var(--muted); font-size: 14px; text-align: right; }
.cc-item-desc { color: var(--muted); font-size: 14px; }
.cc-item-toggle { color: var(--green-dark); font-size: 14px; font-weight: 600; text-align: right;
                  text-decoration: underline; text-underline-offset: 3px; }
.cc-item-toggle::before { content: 'Show steps'; }
.cc-item[open] .cc-item-toggle::before { content: 'Hide steps'; }
.cc-item ol { font-size: 15px; padding-bottom: 12px; max-width: 64ch; }

.cc-faq { margin-bottom: 14px; }
.cc-faq summary { display: list-item; cursor: pointer; font-weight: 600; }
.cc-faq p { margin: 6px 0 0 18px; font-size: 15px; max-width: 64ch; }

.cc-footer { margin-top: 88px; padding-top: 20px; border-top: 2px solid var(--ink);
             display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 32px;
             color: var(--muted); font-size: 14px; }
.cc-footer strong { display: block; color: var(--ink); margin-bottom: 4px; }

@media (max-width: 800px) {
  .home h1 { font-size: 34px; }
  .cc-hero, .cc-row, .cc-steps, .cc-caps, .cc-pairs, .cc-footer { grid-template-columns: 1fr; }
  .cc-hero { gap: 28px; }
  .cc-row { gap: 12px; margin-top: 56px; }
  .cc-row.cc-band { padding: 28px 20px; }
  .cc-mix-labels { display: none; }
}
"

# A Home page section: heading (and an optional note) on the left, content on the right
home_section <- function(title, ..., intro = NULL, band = FALSE) {
  tags$section(class = if (band) "cc-row cc-band" else "cc-row",
               div(h2(title), if (!is.null(intro)) p(class = "cc-row-intro", intro)),
               div(...))
}

# One how-to guide: title, which tab it is on, a one-line summary, and steps that open on click
guide_item <- function(where, title, summary, steps) {
  tags$details(class = "cc-item",
               tags$summary(span(class = "cc-item-title", title),
                            span(class = "cc-item-where", where),
                            span(class = "cc-item-desc", summary),
                            span(class = "cc-item-toggle")),
               tags$ol(lapply(steps, tags$li)))
}

faq_item <- function(q, a, open = FALSE) {
  tags$details(class = "cc-faq", open = if (open) NA else NULL, tags$summary(q), p(a))
}

home_tab <- tabPanel("Home",
                     tags$head(tags$link(rel = "stylesheet",
                                         href = "https://fonts.googleapis.com/css2?family=Public+Sans:wght@400;600;700&display=swap")),
                     div(class = "home",
                         
                         # Title area
                         div(class = "cc-hero",
                             div(
                               h1("Measure the strengths of every U.S. county across seven community capitals."),
                               p(class = "cc-lead",
                                 "The Community Capitals Index combines county data on money, infrastructure, civic life,
              social ties, environment, people, and culture into one adjustable score. Weight the
              capitals for your purpose, see where counties stand, and compare them across state lines."),
                               div(class = "cc-actions",
                                   actionButton("go_explorer", "Explore a state", class = "cc-btn cc-btn-primary"),
                                   actionButton("go_compare", "Compare counties", class = "cc-btn"),
                                   actionButton("go_lookup", "Find counties by score", class = "cc-btn"),
                                   actionButton("go_deep", "Dig into one capital", class = "cc-btn"))
                             ),
                             tags$figure(class = "cc-figure",
                                         if (has_screenshot) {
                                           tags$img(src = "explorer_screenshot.png", alt = "Index Explorer map")
                                         } else {
                                           div(class = "cc-placeholder",
                                               "Screenshot of the Index Explorer map goes here (www/explorer_screenshot.png)")
                                         },
                                         tags$figcaption("The Index Explorer colors each county by its overall index."))
                         ),
                         
                         # The seven capitals as one strip, equally weighted (the default)
                         div(class = "cc-mix",
                             div(class = "cc-mix-bar", role = "img",
                                 `aria-label` = "The seven capitals, each with an equal share of the index",
                                 lapply(capital_info$capital, function(cap)
                                   span(title = cap, style = paste0("background:", capital_colors[[cap]], ";")))),
                             div(class = "cc-mix-labels", `aria-hidden` = "true",
                                 lapply(capital_info$capital, span)),
                             p(class = "cc-mix-note",
                               "Each capital starts with an equal share of the overall index. Move the sliders on the
            Index Explorer to change the mix.")
                         ),
                         
                         # How it works
                         home_section("How it works",
                                      div(class = "cc-steps",
                                          div(span(class = "cc-step-n", "1"), h3("Gather county data"),
                                              p(paste0(nrow(var_info),
                                                       " variables from the Census, CDC, FDIC, FEC, USDA, IRS, and MIT Election Lab, mostly 2020-2025."))),
                                          div(span(class = "cc-step-n", "2"), h3("Score each capital"),
                                              p("Each capital's variables are combined with principal component analysis (PCA)
                  into one score, rescaled 0-100.")),
                                          div(span(class = "cc-step-n", "3"), h3("Weight and combine"),
                                              p("You set how much each capital matters. The overall index is the weighted
                  average of the seven scores.")),
                                          div(span(class = "cc-step-n", "4"), h3("Map and compare"),
                                              p("See scores on a map, drop variables to test sensitivity, and compare any
                  counties nationwide.")))
                         ),
                         
                         # The seven capitals
                         home_section("The seven capitals",
                                      div(class = "cc-caps",
                                          lapply(seq_len(nrow(capital_info)), function(i) {
                                            cap <- capital_info$capital[i]
                                            div(class = "cc-cap",
                                                h3(span(class = "cc-swatch", style = paste0("background:", capital_colors[[cap]], ";")), cap),
                                                p(capital_info$description[i]),
                                                p(class = "cc-muted", capital_examples[[cap]]))
                                          }),
                                          div(class = "cc-cap",
                                              h3(actionLink("go_about", "Full variable list and sources")),
                                              p(class = "cc-muted", "Every variable, its source, and how it is calculated, on the
                  About & Methods tab.")))
                         ),
                         
                         # Reading the scores
                         home_section("Reading the scores", band = TRUE,
                                      div(class = "cc-pairs",
                                          div(h3("Scores are relative, not absolute"),
                                              p("Every state has a county at 0 and one at 100. A 0 means lowest in the state,
                  not no capital.")),
                                          div(h3("State scores and national scores differ"),
                                              p("Index Explorer and Capital Deep Dive rank counties within a state. Compare Counties and County Lookup use one national PCA, so the same county gets different numbers.")),
                                          div(h3("Higher always means more capital"),
                                              p("Variables like poverty or no internet are reversed before scoring so the
                  direction is consistent.")),
                                          div(h3("Your weights change the ranking"),
                                              p("The overall index reflects the weights you choose. There is no single correct
                  ranking.")))
                         ),
                         
                         # Intended users and uses
                         home_section("Intended users and uses",
                                      div(class = "cc-uses",
                                          p(strong("Community action agencies: "),
                                            "find counties with low human and financial capital to target outreach."),
                                          p(strong("Planners and local officials: "),
                                            "see which strengths a county can build on, not only its needs."),
                                          p(strong("Project evaluators: "),
                                            "weight natural and political capital more heavily when reviewing a project like a mine."),
                                          p(strong("Researchers and students: "),
                                            "test how sensitive rankings are to variables and weights."),
                                          h3("Not intended for"),
                                          tags$ul(tags$li("Ranking quality of life or how good a place is to live"),
                                                  tags$li("Sole basis for funding or eligibility decisions"),
                                                  tags$li("Conclusions about individuals or neighborhoods within a county")))
                         ),
                         
                         # How-to guides
                         home_section("How-to guides",
                                      intro = "Open a guide to see its steps.",
                                      div(
                                        guide_item("Index Explorer", "Set weights and read the map",
                                                   "Pick a state, move the sliders, and hover over county for its index and rank.",
                                                   c("Choose a state from the State menu. The other tabs use this state too.",
                                                     "Move the capital sliders. Weights are rescaled to add to 1 (shown under the sliders).",
                                                     "Hover a county to see its index value, its rank in the state, and any data warning.",
                                                     "Press Reset to equal weights to start over.")),
                                        guide_item("Capital Deep Dive", "Drop variables and see what changes",
                                                   "Uncheck a variable to see its effect on scores, contributions, and the index.",
                                                   c("Choose a capital in the top right. The state is the one picked on the Index Explorer.",
                                                     "Uncheck variables in the sidebar. Each capital needs at least 2.",
                                                     "The contribution chart shows each variable's share of the capital score.",
                                                     "Your choices also change the Index Explorer map and the Compare Counties scores.")),
                                        guide_item("Capital Deep Dive", "Read the biplot",
                                                   "Right means more capital. Arrows show which variables pull counties which way.",
                                                   c("The horizontal axis (PC1) is the capital score: further right means more capital.",
                                                     "Arrows point toward higher values of a variable; reversed variables are flipped.",
                                                     "Gray dots are every county in the state. One county is labeled to start; type to add up to 8.",
                                                     "The vertical axis is a second pattern that is not scored.",
                                                     "In states with fewer than 8 counties, read the biplot with caution.")),
                                        guide_item("Compare Counties", "Compare counties across states",
                                                   "Pick up to 8 counties. Variables checked in the Deep Dive also apply here.",
                                                   c("Click the county box and type to search for a county in any state.",
                                                     "Keep typing to add more counties (up to 8); click the x on a county to remove it.",
                                                     "Set the capital weights. These are separate from the Index Explorer weights.",
                                                     "The table shows each county's rank among your picks and its national rank.",
                                                     "Scores here come from one national PCA, so they differ from the state tabs.")),
                                        guide_item("County Lookup", "Find counties by score",
                                                   "Not sure which counties to look at? Describe the scores you want and see every match.",
                                                   c("Choose one or more capitals in the first box.",
                                                     "Pick greater than, less than, approximately (within 5 points), or between, and type a score from 0 to 100.",
                                                     "For between, two boxes appear so you can type the low and high score.",
                                                     "Matching counties are colored on the map and listed in the table, highest first.",
                                                     "Scores are national, like Compare Counties, and use the variables checked on the Capital Deep Dive tab.")),
                                        guide_item("All tabs", "Understand data warnings",
                                                   "What the warning icon means and when to treat a score with caution.",
                                                   c("A yellow banner on the Index Explorer counts the counties with warnings in the state.",
                                                     "Those counties are listed under the map, and their hover labels show the warning.",
                                                     "Warnings mean small samples or estimated, modeled, or adjusted values.",
                                                     "Treat a flagged county's score as approximate, especially small differences.")),
                                        guide_item("Worked example", "Evaluating a mining project",
                                                   "A step-by-step scenario using custom weights in one state.",
                                                   c("On the Index Explorer, choose the state where the project is proposed.",
                                                     "Raise the Natural and Political sliders and lower the others.",
                                                     "Hover the counties near the site to see how they rank under these weights.",
                                                     "In the Capital Deep Dive, open Natural to see which variables drive those scores.",
                                                     "On Compare Counties, compare the site's county with similar counties in other states.")))
                         ),
                         
                         # Limitations
                         home_section("Limitations",
                                      tags$ul(tags$li("Small counties have noisy survey and election data; turnout is smoothed toward the state average."),
                                              tags$li("Some missing values are filled with the state median or modeled."),
                                              tags$li("Data years range from 2020 to 2025 across sources."),
                                              tags$li("PCA is less stable in states with few counties."),
                                              tags$li("Natural capital leaves out air quality: EPA monitors cover only about 30% of counties, mostly larger ones. Soil values are less reliable where little of the county has a soil survey."),
                                              tags$li("Alaska and Hawaii are not mapped. Connecticut uses its planning regions."),
                                              tags$li("Some variable choices involve value judgments."))
                         ),
                         
                         # FAQ
                         home_section("Frequently asked questions",
                                      faq_item("Why did my county's score change between tabs?",
                                               "The Compare Counties tab scores counties against the whole country; the other tabs
                 score them against their own state.", open = TRUE),
                                      faq_item("Why does a well-off county score low on a capital?",
                                               "Scores are relative to the state, and each capital measures something different
                 from income. A wealthy rural county can still have few transit stops or hospitals.
                 The Capital Deep Dive shows which variables drive a score."),
                                      faq_item("Why isn't my state on the map?",
                                               "Alaska and Hawaii have no county outlines in the map data, so they are not offered on
                 the Index Explorer. Their counties still appear in the Compare Counties table and chart."),
                                      faq_item("Can I download the data?",
                                               "The app does not have a download option. Every source is listed on the About & Methods tab.")
                         ),
                         
                         # Footer
                         div(class = "cc-footer",
                             div(strong("About this tool"),
                                 p(paste0("Built for STAT 711 with ", app_partner, ".")),
                                 p(paste0("Created by ", app_authors, ", with guidance and assistance from ", app_advisors, ".")),
                                 p(paste0("Last updated ", app_updated, ". Data through 2025."))),
                             div(strong("How to cite"),
                                 p(paste0(app_cite, " (", app_year, "). Community Capitals Index [Shiny app]. ", app_url))),
                             div(strong("Contact"),
                                 p(paste("Questions or feedback:", app_contact))))
                     )
)

# UI

ui <- navbarPage(
  "Community Capitals",
  id = "nav",
  header = tags$head(tags$style(HTML(home_css))),
  
  home_tab,
  
  # Index explorer
  tabPanel("Index Explorer",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               h3(textOutput("header_title", inline = TRUE)),
               p("Adjust the weights for each capital on the left to see how the overall index changes across counties.
        Hover over a county to see its index value and ranking. See the Home tab for how-to guides and the
        About & Methods tab for methodology."),
               p(em(textOutput("data_note", inline = TRUE)))
           ),
           
           uiOutput("reliability_note"),
           
           fluidRow(
             column(4,
                    selectInput("state", "State", choices = state_choices, selected = "vermont"),
                    wellPanel(
                      h4("Capital Weights"),
                      lapply(capital_info$capital, function(cap) {
                        sliderInput(paste0("w_", cap), cap, min = 0, max = 1,
                                    value = round(1 / 7, 2), step = 0.01)
                      }),
                      actionButton("reset", "Reset to equal weights"),
                      br(), br(),
                      h5("Weights used (rescaled to add to 1):"),
                      tableOutput("weight_table")
                    )
             ),
             column(8,
                    tags$style(".leaflet-container { background: white; }"),
                    leafletOutput("map", height = 650),
                    br(),
                    uiOutput("flag_table_ui")
             )
           )
  ),
  
  # Capital deep dive
  tabPanel("Capital Deep Dive",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               fluidRow(
                 column(8, h3(textOutput("cap_title", inline = TRUE)),
                        p(textOutput("cap_description")),
                        p(strong("Method: "), textOutput("cap_method", inline = TRUE))),
                 column(4, selectInput("deep_cap", "Choose a capital",
                                       choices = capital_info$capital))
               )
           ),
           sidebarLayout(
             sidebarPanel(width = 4,
                          h4(textOutput("mini_map_title", inline = TRUE)),
                          leafletOutput("mini_map", height = 300),
                          br(),
                          h4("Variables"),
                          p("Uncheck a variable to drop it. The capital score, contributions, and index will update."),
                          p(em(textOutput("cap_status", inline = TRUE))),
                          lapply(capital_info$capital, function(cap) {
                            vars <- var_info$variable[var_info$capital == cap]
                            conditionalPanel(
                              condition = sprintf("input.deep_cap == '%s'", cap),
                              checkboxGroupInput(paste0("inc_", cap), NULL,
                                                 choices = vars, selected = vars)
                            )
                          }),
                          actionButton("include_all", "Select all variables")
             ),
             mainPanel(width = 8,
                       h4("Variable Contribution"),
                       plotOutput("contrib_plot", height = "auto"),
                       tableOutput("var_table"),
                       h4(textOutput("county_plot_title", inline = TRUE)),
                       plotOutput("county_plot", height = 300),
                       
                       h4(textOutput("biplot_title", inline = TRUE)),
                       p(em("The counties picked here only mark positions on this plot. They do not change any score,
                            map, ranking, or the PCA itself (it always uses every county in the state).")),
                       fluidRow(
                         column(12, selectizeInput("bp_counties", "Counties to show (type to add up to 8)",
                                                   choices = NULL, multiple = TRUE, width = "100%",
                                                   options = list(maxItems = 8,
                                                                  placeholder = "Search for counties...")))
                       ),
                       plotOutput("biplot", height = 480),
                       p(em(textOutput("biplot_note", inline = TRUE)))
             )
           ),
           br(), br()
  ),
  # Compare counties (any counties, any states)
  tabPanel("Compare Counties",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               h3("County Comparison"),
               p("Pick any counties, in any state, and only those counties are colored on the map. Scores on this tab
        come from one national PCA (all counties together, rescaled 0-100), so they are comparable across state
        lines. They will differ from the within-state scores on the Index Explorer."),
               p(em(textOutput("cmp_note", inline = TRUE)))
           ),
           fluidRow(
             column(4,
                    wellPanel(
                      h4("Counties to compare"),
                      selectizeInput("cmp_counties", "Counties to show (type to add up to 8)",
                                     choices = NULL, multiple = TRUE, width = "100%",
                                     options = list(maxItems = 8, maxOptions = 100,
                                                    placeholder = "Search for counties..."))
                    ),
                    wellPanel(
                      h4("Capital Weights"),
                      lapply(nat_caps, function(cap) {
                        sliderInput(paste0("cw_", cap), cap, min = 0, max = 1,
                                    value = round(1 / length(nat_caps), 2), step = 0.01)
                      }),
                      actionButton("cmp_reset", "Reset to equal weights"),
                      p(em("Variables used are the ones checked on the Capital Deep Dive tab."))
                    )
             ),
             column(8,
                    leafletOutput("cmp_map", height = 480),
                    uiOutput("cmp_unmapped"),
                    br(),
                    h4("Index and rankings"),
                    tableOutput("cmp_table"),
                    h4("Capital scores (0-100, national)"),
                    plotOutput("cmp_plot", height = 320),
                    uiOutput("cmp_warn_ui")
             )
           ),
           br(), br()
  ),
  # County lookup (the reverse of Compare Counties: describe the scores, find the counties)
  tabPanel("County Lookup",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               h3("County Lookup"),
               p("Not sure which counties or states to look at? Describe the capital scores you are interested in and
        every matching county in the country is colored on the map and listed below. Scores here come from the same
        national PCA as Compare Counties (all counties together, rescaled 0-100), so they will differ from the
        within-state scores on the Index Explorer."),
               p(em("Variables used are the ones checked on the Capital Deep Dive tab."))
           ),
           tags$style(HTML("
             .lk-row { display:flex; flex-wrap:wrap; align-items:center; gap:12px; background:#fff;
                       border:1px solid #d9dfdc; border-left:4px solid #2e7d6b; border-radius:5px;
                       padding:10px 14px; margin-bottom:10px; }
             .lk-cap { font-weight:600; min-width:170px; }
             .lk-field .form-group { margin-bottom:0; }
             .lk-between { display:flex; align-items:center; gap:10px; }
             .lk-unit { color:#5d6a6e; font-size:13px; }
           ")),
           wellPanel(
             h4("Search criteria"),
             selectizeInput("lk_caps", "Show me counties with... (pick the capitals you care about)",
                            choices = capital_info$capital, multiple = TRUE, width = "100%",
                            options = list(maxItems = length(capital_info$capital),
                                           placeholder = "Choose one or more capitals...")),
             # one bar per capital; each bar appears when its capital is picked and keeps its own condition
             lapply(capital_info$capital, function(cap) {
               conditionalPanel(
                 sprintf("input.lk_caps && input.lk_caps.indexOf('%s') >= 0", cap),
                 div(class = "lk-row",
                     div(class = "lk-cap", paste(cap, "capital score is")),
                     div(class = "lk-field",
                         selectInput(paste0("lk_op_", cap), NULL, width = "160px", selected = "gt",
                                     choices = c("greater than" = "gt", "less than" = "lt",
                                                 "approximately" = "approx", "between" = "between"))),
                     conditionalPanel(
                       sprintf("input.lk_op_%s != 'between'", cap),
                       div(class = "lk-field",
                           numericInput(paste0("lk_val_", cap), NULL, value = 75,
                                        min = 0, max = 100, step = 1, width = "90px"))),
                     conditionalPanel(
                       sprintf("input.lk_op_%s == 'between'", cap),
                       div(class = "lk-field lk-between",
                           numericInput(paste0("lk_lo_", cap), NULL, value = 25,
                                        min = 0, max = 100, step = 1, width = "90px"),
                           span("and"),
                           numericInput(paste0("lk_hi_", cap), NULL, value = 75,
                                        min = 0, max = 100, step = 1, width = "90px"))),
                     span(class = "lk-unit", "(score 0-100)")))
             }),
             conditionalPanel("input.lk_caps && input.lk_caps.length > 1",
                              radioButtons("lk_match", "A county must meet...",
                                           choices = c("all of the conditions" = "all", "any of the conditions" = "any"),
                                           inline = TRUE)),
             p(em("Approximately means within 5 points either way."))
           ),
           uiOutput("lk_summary"),
           leafletOutput("lk_map", height = 480),
           uiOutput("lk_unmapped"),
           br(),
           uiOutput("lk_table_ui"),
           br(), br()
  ),
  # Methodology and reference
  tabPanel("About & Methods",
           fluidRow(
             column(10, offset = 1,
                    h2("About the Project"),
                    p("The Community Capitals Framework describes communities through seven types of capital:
          natural, cultural, human, social, political, financial, and built. This project reviews
          quantitative approaches to measuring the framework (Schmitt, Ringwood & Watson, Mueller,
          Cruz, Taylor) and tests whether a standardized community capitals index is feasible for
          planning and evaluation, using 2020-2024 county data. All seven capitals use
          one merged county file (big2_county_capitals_merged.csv), with one row per county.
          Counties are matched to the map by state and county name."),
                    p("Some county values are estimates. Small counties have noisy survey and election data, so
          turnout is smoothed toward the state average, a few implausible values (for example eligible-voter
          counts inflated by prisons or military bases) were recomputed from households, and some missing values
          (such as open space in Alaska and Hawaii) were modeled. Counties with any estimated or small-sample
          value carry a warning on the Index Explorer tab and may not be entirely accurate."),
                    p("Users can choose how much each capital matters for their purpose. For example, someone
          evaluating a mining project might care more about natural and political capital than human capital."),
                    
                    h3("Descriptions of Capitals"),
                    tableOutput("cap_desc_table"),
                    
                    h3("Methodology for Each Capital"),
                    tableOutput("method_table"),
                    p("Each capital score is rescaled from 0 to 100. The overall index is the weighted
          average of the seven capital scores using the weights chosen on the Index Explorer tab."),
                    
                    h3("Sources"),
                    tableOutput("source_table"),
                    
                    h3(textOutput("county_heading", inline = TRUE)),
                    tableOutput("county_table"),
                    br()
             )
           )
  )
)

# Server

server <- function(input, output, session) {
  
  # "Addison" -> "Addison County"; parishes and independent cities keep their own name
  county_label <- function(x) {
    # names in the merged CSV already end in "County", "Parish", etc.; only bare map names get one added
    ifelse(grepl("(County|Parish|Borough|Census Area|Municipality|city|City|Planning Region)$", x),
           x, paste(x, "County"))
  }
  
  # HTML note added to hover labels for counties with a data warning
  flag_html <- function(note) {
    ifelse(is.na(note) | note == "", "",
           paste0("<br><span style='color:#b45309'>&#9888; ",
                  gsub("; ", "<br>&#9888; ", htmltools::htmlEscape(note), fixed = TRUE),
                  "</span>"))
  }
  
  # Home page buttons jump to the other tabs
  observeEvent(input$go_explorer, updateNavbarPage(session, "nav", selected = "Index Explorer"))
  observeEvent(input$go_deep,     updateNavbarPage(session, "nav", selected = "Capital Deep Dive"))
  observeEvent(input$go_compare,  updateNavbarPage(session, "nav", selected = "Compare Counties"))
  observeEvent(input$go_lookup,   updateNavbarPage(session, "nav", selected = "County Lookup"))
  observeEvent(input$go_about,    updateNavbarPage(session, "nav", selected = "About & Methods"))
  
  # the selected state's counties, map, and data
  sel_state <- reactive({ state_data[[req(input$state)]] })
  
  output$header_title <- renderText({
    paste("Community Capitals Index for", sel_state()$name, "Counties")
  })
  
  output$data_note <- renderText({
    st  <- sel_state()
    msg <- "All seven capitals use real county data."
    if (st$n_imputed > 0) {
      msg <- paste0(msg, " ", st$n_imputed, " missing values were filled with the state median.")
    }
    if (length(st$unusable) > 0) {
      msg <- paste0(msg, " Not available for this state: ",
                    paste(st$unusable, collapse = "; "), ".")
    }
    msg
  })
  
  output$reliability_note <- renderUI({
    st <- sel_state()
    n  <- sum(st$flags$low)
    if (n == 0) return(NULL)
    div(style = "background-color:#fff3cd; color:#664d03; border:1px solid #ffecb5; padding:10px 15px; margin-bottom:15px; border-radius:5px;",
        strong("Data warning: "),
        paste0(n, " of ", nrow(st$flags), " counties in ", st$name,
               " have values based on small samples or estimated/modeled data, so their scores may not be entirely accurate. ",
               "These counties are listed below the map, and their hover labels include a note."))
  })
  
  output$flag_table_ui <- renderUI({
    fl <- sel_state()$flags
    if (!any(fl$low)) return(NULL)
    tagList(h4("Counties with data warnings"),
            div(style = "max-height:260px; overflow-y:auto;", tableOutput("flag_table")))
  })
  
  output$flag_table <- renderTable({
    fl <- sel_state()$flags
    fl <- fl[fl$low, , drop = FALSE]
    data.frame(County = county_label(fl$County), Warning = fl$note)
  })
  
  # weights + index
  weights <- reactive({
    w <- sapply(capital_info$capital, function(cap) input[[paste0("w_", cap)]])
    if (sum(w) == 0) w <- rep(1, length(w))   # avoid dividing by zero
    w / sum(w)
  })
  
  observeEvent(input$reset, {
    for (cap in capital_info$capital) {
      updateSliderInput(session, paste0("w_", cap), value = round(1 / 7, 2))
    }
  })
  
  output$weight_table <- renderTable({
    data.frame(Capital = capital_info$capital, Weight = round(weights(), 3))
  })
  
  # which variables are currently checked for a capital
  included_vars <- function(cap) {
    v <- input[[paste0("inc_", cap)]]
    if (is.null(v)) character(0) else v
  }
  
  # checked variables that this state actually has data for
  usable_vars <- function(cap) {
    v <- included_vars(cap)
    v[!v %in% sel_state()$unusable]
  }
  
  # recompute every capital score from the selected variables
  capital_calc <- reactive({
    st     <- sel_state()
    scores <- data.frame(county = st$counties)
    n      <- length(st$counties)
    contribs <- list()
    
    for (cap in capital_info$capital) {
      vars   <- usable_vars(cap)
      method <- capital_info$method[capital_info$capital == cap]
      min_n  <- if (method == "PCA") 2 else 1
      
      if (length(vars) < min_n) {
        scores[[cap]] <- rep(NA_real_, n)
        contribs[[cap]] <- data.frame(Variable = character(0),
                                      Source = character(0),
                                      Contribution = numeric(0))
        next
      }
      
      dat <- st$data[, vars, drop = FALSE]
      
      if (method == "PCA") {
        sc      <- score_capital(st$data, vars)   # shared with the Compare tab
        score   <- sc$score
        contrib <- sc$contrib
      } else {
        score <- rowMeans(scale(dat))
        contrib <- rep(1 / length(vars), length(vars))
      }
      
      scores[[cap]] <- rescale(as.numeric(score))
      contribs[[cap]] <- data.frame(
        Variable = vars,
        Source = var_info$source[match(vars, var_info$variable)],
        Contribution = round(contrib, 3)
      )
    }
    list(scores = scores, contributions = contribs)
  })
  
  # overall index, leaving out capitals with no score and renormalizing weights
  index_data <- reactive({
    cs   <- capital_calc()$scores
    caps <- capital_info$capital
    w    <- weights()
    
    ok <- caps[sapply(caps, function(cp) !all(is.na(cs[[cp]])))]
    
    df <- cs
    if (length(ok) == 0) {
      df$index <- NA_real_
    } else {
      w_ok <- w[caps %in% ok]
      if (sum(w_ok) == 0) w_ok <- rep(1, length(ok))
      w_ok <- w_ok / sum(w_ok)
      df$index <- as.numeric(as.matrix(df[, ok, drop = FALSE]) %*% w_ok)
    }
    df$rank <- rank(-df$index, ties.method = "min")
    df
  })
  
  # map: base layer, zoomed to whichever state is selected
  output$map <- renderLeaflet({
    # No tile layer: the county polygons are drawn from the maps package,
    # so no basemap (or API key) is needed.
    # Map is fixed in place: no dragging or zooming (it still zooms to the
    # selected state automatically, and hover labels still work)
    leaflet(options = leafletOptions(attributionControl = FALSE,
                                     zoomControl = FALSE,
                                     dragging = FALSE,
                                     scrollWheelZoom = FALSE,
                                     doubleClickZoom = FALSE,
                                     touchZoom = FALSE,
                                     boxZoom = FALSE,
                                     keyboard = FALSE)) %>%
      setView(lng = -96, lat = 38, zoom = 4)
  })
  
  # The map only exists once its tab has been opened (Home is the first tab), so the
  # two observers below wait for that; otherwise their updates would be lost.
  observe({
    req(input$nav == "Index Explorer")
    rng <- sel_state()$map$range
    leafletProxy("map") %>% fitBounds(rng[1], rng[3], rng[2], rng[4])
  })
  
  # map: county colors and labels, redrawn when the state or index changes
  observe({
    req(input$nav == "Index Explorer")
    st  <- sel_state()
    df  <- index_data()
    matched <- match(st$map$county, df$county)
    vals  <- df$index[matched]
    ranks <- df$rank[matched]
    fnote <- st$flags$note[match(st$map$county, st$flags$County)]
    
    pal <- colorNumeric("YlGn", domain = df$index, na.color = "#d9d9d9")
    
    nm <- county_label(st$map$county)
    labels <- ifelse(is.na(matched),
                     paste0("<b>", nm, "</b><br>No data"),
                     paste0("<b>", nm, "</b><br>",
                            "Index value: ", round(vals, 1), "<br>",
                            "Ranking: ", ranks, " of ", nrow(df), flag_html(fnote)))
    
    leafletProxy("map") %>%
      clearShapes() %>%
      clearControls() %>%
      addPolygons(data = st$map,
                  fillColor = pal(vals), fillOpacity = 0.8,
                  color = "white", weight = 1,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#333",
                                                      bringToFront = TRUE)) %>%
      addLegend(pal = pal, values = df$index, title = "Index", position = "bottomright")
  })
  
  # deep dive: mini map of the selected capital's score, redrawn whenever
  # the capital or its checked variables change. Locked in place like the main map.
  output$mini_map_title <- renderText({ paste(current_cap(), "Capital Score by County") })
  
  output$mini_map <- renderLeaflet({
    st     <- sel_state()
    cs     <- capital_calc()$scores
    scores <- cs[[current_cap()]][match(st$map$county, cs$county)]
    rng    <- st$map$range
    fnote  <- st$flags$note[match(st$map$county, st$flags$County)]
    
    m <- leaflet(options = leafletOptions(attributionControl = FALSE,
                                          zoomControl = FALSE,
                                          dragging = FALSE,
                                          scrollWheelZoom = FALSE,
                                          doubleClickZoom = FALSE,
                                          touchZoom = FALSE,
                                          boxZoom = FALSE,
                                          keyboard = FALSE)) %>%
      fitBounds(rng[1], rng[3], rng[2], rng[4])
    
    nm <- county_label(st$map$county)
    if (all(is.na(scores))) {
      # not enough variables checked: grey counties
      return(m %>% addPolygons(data = st$map, fillColor = "#cccccc", fillOpacity = 0.8,
                               color = "white", weight = 1,
                               label = paste0(nm, ": not enough variables selected")))
    }
    
    pal <- colorNumeric("YlGn", domain = c(0, 100), na.color = "#d9d9d9")
    labels <- ifelse(is.na(scores),
                     paste0("<b>", nm, "</b><br>No data"),
                     paste0("<b>", nm, "</b><br>",
                            current_cap(), " score: ", round(scores, 1), flag_html(fnote)))
    m %>%
      addPolygons(data = st$map,
                  fillColor = pal(scores), fillOpacity = 0.8,
                  color = "white", weight = 1,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#333",
                                                      bringToFront = TRUE)) %>%
      addLegend(pal = pal, values = c(0, 100), title = "Score", position = "bottomright")
  })
  
  # deep dive: capital chosen from the dropdown
  current_cap <- reactive({ req(input$deep_cap) })
  
  output$cap_title <- renderText({ paste(current_cap(), "Capital:", sel_state()$name) })
  output$cap_description <- renderText({
    capital_info$description[capital_info$capital == current_cap()]
  })
  output$cap_method <- renderText({
    capital_info$method[capital_info$capital == current_cap()]
  })
  output$county_plot_title <- renderText({
    paste(current_cap(), "Capital Score by County (0-100)")
  })
  
  output$cap_status <- renderText({
    cap    <- current_cap()
    n      <- length(usable_vars(cap))
    all_v  <- var_info$variable[var_info$capital == cap]
    total  <- sum(!all_v %in% sel_state()$unusable)
    method <- capital_info$method[capital_info$capital == cap]
    min_n  <- if (method == "PCA") 2 else 1
    extra  <- if (total < length(all_v)) {
      paste0(" (", length(all_v) - total, " variable(s) have no usable data for this state.)")
    } else ""
    if (n < min_n) {
      paste0("Only ", n, " of ", total, " variables selected. At least ", min_n,
             " needed, so this capital is left out of the index.", extra)
    } else {
      paste0(n, " of ", total, " variables included.", extra)
    }
  })
  
  observeEvent(input$include_all, {
    cap <- current_cap()
    updateCheckboxGroupInput(session, paste0("inc_", cap),
                             selected = var_info$variable[var_info$capital == cap])
  })
  
  output$var_table <- renderTable({
    capital_calc()$contributions[[current_cap()]]
  }, digits = 3)
  
  output$contrib_plot <- renderPlot({
    ct <- capital_calc()$contributions[[current_cap()]]
    shiny::validate(shiny::need(nrow(ct) > 0, "Not enough variables selected for this capital."))
    par(mar = c(4, 24, 1, 1))   # room for long variable names
    barplot(rev(ct$Contribution), names.arg = rev(ct$Variable), horiz = TRUE,
            las = 1, col = "#2e7d6b", xlab = "Contribution", cex.names = 0.8)
  }, height = function() {
    # taller when many variables are checked (Natural has the most)
    max(300, 24 * length(usable_vars(current_cap())) + 60)
  })
  
  output$county_plot <- renderPlot({
    cs     <- capital_calc()$scores
    scores <- cs[[current_cap()]]
    shiny::validate(shiny::need(!all(is.na(scores)), "Not enough variables selected for this capital."))
    ord <- order(scores, decreasing = TRUE)
    par(mar = c(7, 4, 1, 1))
    barplot(scores[ord], names.arg = cs$county[ord], las = 2,
            col = "#8bc4a8", ylab = "Score", ylim = c(0, 100))
  })
  
  
  # deep dive biplot. The picked counties are purely visual: nothing else reads input$bp_counties.
  observeEvent(sel_state(), {
    cty <- sel_state()$counties
    updateSelectizeInput(session, "bp_counties", choices = cty,
                         selected = cty[1])   # start with one county; the user types to add more
  })
  
  # the same PCA the capital score uses (all counties in the state, checked variables)
  bp_fit <- reactive({
    st   <- sel_state()
    vars <- usable_vars(current_cap())
    shiny::validate(shiny::need(length(vars) >= 2, "Not enough variables selected for this capital."))
    shiny::validate(shiny::need(nrow(st$data) >= 3, "Not enough counties in this state for a biplot."))
    list(sc = score_capital(st$data, vars), vars = vars)
  })
  
  output$biplot_title <- renderText({
    paste(current_cap(), "Biplot:", sel_state()$name, "counties")
  })
  
  output$biplot_note <- renderText({
    n   <- length(sel_state()$counties)
    msg <- paste("Right = more capital (PC1 is the score used in the index). Up/down (PC2) is a second pattern",
                 "that is not scored. Arrows point toward higher values of a variable; variables marked reversed",
                 "are flipped so that pointing right is always good. Gray dots are every county in the state.")
    if (n < 8) {
      msg <- paste(msg, "This state has only", n, "counties, so the biplot is not very reliable.")
    }
    msg
  })
  
  output$biplot <- renderPlot({
    fit  <- bp_fit()
    st   <- sel_state()
    pca  <- fit$sc$pca
    flip <- fit$sc$flip
    pc1  <- pca$x[, 1] * flip
    pc2  <- pca$x[, 2]
    ld   <- cbind(pca$rotation[, 1] * flip, pca$rotation[, 2])
    ve   <- 100 * pca$sdev^2 / sum(pca$sdev^2)
    
    # arrows scaled so the longest reaches about 80% of the county cloud
    k  <- 0.8 * min(max(abs(pc1)) / max(max(abs(ld[, 1])), 1e-9),
                    max(abs(pc2)) / max(max(abs(ld[, 2])), 1e-9))
    ax <- ld[, 1] * k
    ay <- ld[, 2] * k
    xl <- range(c(pc1, ax, 0)); yl <- range(c(pc2, ay, 0))
    xl <- xl + c(-1, 1) * 0.08 * diff(xl); yl <- yl + c(-1, 1) * 0.08 * diff(yl)
    
    pick <- intersect(input$bp_counties, st$counties)   # just a highlight, nothing else uses it
    i    <- match(pick, st$counties)
    cols <- hcl.colors(max(length(pick), 1), "Dark 3")
    
    # ggplot2 + ggrepel: arrow labels and county labels share ONE repel layer,
    # so they push away from each other as well as from the points and arrow tips
    pts  <- data.frame(pc1 = pc1, pc2 = pc2)
    arr  <- data.frame(xend = ax, yend = ay)
    sel  <- data.frame(pc1 = pc1[i], pc2 = pc2[i], fill = cols[seq_along(pick)])
    lab_df <- rbind(
      data.frame(x = ax, y = ay, label = short_label(fit$vars),
                 color = "#1b5e4f", size = if (length(fit$vars) > 6) 3.3 else 3.8),
      data.frame(x = pc1[i], y = pc2[i], label = pick, color = "#111111", size = 4)
    )
    
    ggplot() +
      geom_hline(yintercept = 0, color = "grey88") +
      geom_vline(xintercept = 0, color = "grey88") +
      geom_point(data = pts, aes(pc1, pc2), color = "grey50", alpha = 0.35, size = 1.8) +
      geom_segment(data = arr, aes(x = 0, y = 0, xend = xend, yend = yend),
                   color = "#2e7d6b", linewidth = 0.8,
                   arrow = arrow(length = unit(0.08, "inches"))) +
      geom_point(data = sel, aes(pc1, pc2, fill = fill), shape = 21, color = "black", size = 4.5) +
      geom_text_repel(data = lab_df, aes(x, y, label = label, color = color, size = size),
                      fontface = "bold", bg.color = "white", bg.r = 0.15,   # white halo
                      box.padding = 0.4, point.padding = 0.3,
                      min.segment.length = 0.2, segment.color = "grey60",
                      max.overlaps = Inf, seed = 42) +
      scale_fill_identity() + scale_color_identity() + scale_size_identity() +
      coord_cartesian(xlim = xl, ylim = yl) +
      labs(x = sprintf("PC1: the capital score (%.0f%% of variance)", ve[1]),
           y = sprintf("PC2: second pattern, not scored (%.0f%%)", ve[2])) +
      theme_minimal(base_size = 13) +
      theme(panel.grid = element_blank(), axis.line = element_line(color = "grey40"))
  })
  
  # cover page tables
  output$cap_desc_table <- renderTable({
    data.frame(Capital = capital_info$capital, Description = capital_info$description)
  })
  
  output$method_table <- renderTable({
    data.frame(Capital = capital_info$capital, Method = capital_info$method,
               Notes = capital_info$notes)
  })
  
  output$source_table <- renderTable({
    data.frame(Capital = var_info$capital, Variable = var_info$variable,
               Source = var_info$source, Definition = var_info$definition)
  })
  
  output$county_heading <- renderText({
    paste("County Information:", sel_state()$name)
  })
  
  output$county_table <- renderTable({ sel_state()$county_info })
  
  
  # Compare Counties tab
  
  output$cmp_note <- renderText({
    "All seven capitals use real county data."
  })
  
  # county choices are sent from the server because there are ~3,000 of them
  updateSelectizeInput(session, "cmp_counties", choices = sort(nat$label), server = TRUE)
  
  # the counties currently picked (repeats dropped)
  cmp_sel <- reactive({
    unique(input$cmp_counties)
  })
  
  cmp_weights <- reactive({
    vapply(nat_caps, function(cap) {
      x <- input[[paste0("cw_", cap)]]
      if (is.null(x)) 1 / length(nat_caps) else x
    }, numeric(1))
  })
  
  observeEvent(input$cmp_reset, {
    for (cap in nat_caps) {
      updateSliderInput(session, paste0("cw_", cap), value = round(1 / length(nat_caps), 2))
    }
  })
  
  # national capital scores for every county (one PCA per capital, rescaled 0-100 across the nation)
  nat_calc <- reactive({
    scores <- data.frame(label = nat$label, stringsAsFactors = FALSE)
    for (cap in nat_caps) {
      vars <- included_vars(cap)
      vars <- vars[!vars %in% nat_unusable]
      if (length(vars) < 2) {
        scores[[cap]] <- NA_real_
        next
      }
      scores[[cap]] <- rescale(score_capital(nat_dat, vars)$score)
    }
    scores
  })
  
  # national index and national rank
  nat_index <- reactive({
    cs <- nat_calc()
    w  <- cmp_weights()
    ok <- nat_caps[vapply(nat_caps, function(cp) !all(is.na(cs[[cp]])), logical(1))]
    if (length(ok) == 0) {
      cs$index <- NA_real_
    } else {
      w_ok <- w[ok]
      if (sum(w_ok) == 0) w_ok <- rep(1, length(ok))
      w_ok <- w_ok / sum(w_ok)
      cs$index <- pmin(pmax(as.numeric(as.matrix(cs[, ok, drop = FALSE]) %*% w_ok), 0), 100)
    }
    cs$rank_nat <- rank(-cs$index, ties.method = "min")
    cs
  })
  
  # the picked counties, ranked among themselves
  cmp_data <- reactive({
    sel <- cmp_sel()
    shiny::validate(shiny::need(length(sel) > 0, "Pick at least one county to compare."))
    d <- nat_index()
    d <- d[match(sel, d$label), , drop = FALSE]
    d$rank_sel <- rank(-d$index, ties.method = "min")
    d[order(d$rank_sel), , drop = FALSE]
  })
  
  # map: all counties gray, drawn once. Picked counties are colored on top.
  output$cmp_map <- renderLeaflet({
    m <- leaflet(options = leafletOptions(attributionControl = FALSE,
                                          zoomControl = FALSE,
                                          dragging = FALSE,
                                          scrollWheelZoom = FALSE,
                                          doubleClickZoom = FALSE,
                                          touchZoom = FALSE,
                                          boxZoom = FALSE,
                                          keyboard = FALSE)) %>%
      fitBounds(-125, 24, -66.5, 50)
    if (compare_map_ok) {
      m <- m %>% addPolygons(data = nat_map, fillColor = "#d9d9d9", fillOpacity = 1,
                             color = "white", weight = 0.4,
                             options = pathOptions(interactive = FALSE))
    }
    m
  })
  
  observe({
    sel   <- cmp_sel()
    proxy <- leafletProxy("cmp_map") %>% clearGroup("sel") %>% clearControls()
    idx   <- if (compare_map_ok) which(nat_poly_label %in% sel) else integer(0)
    if (length(idx) == 0) {
      proxy %>% fitBounds(-125, 24, -66.5, 50)
      return(invisible(NULL))
    }
    d    <- nat_index()
    lab  <- nat_poly_label[idx]
    r    <- match(lab, d$label)
    pick <- match(sel, d$label)
    prk  <- rank(-d$index[pick], ties.method = "min")
    rk   <- prk[match(lab, sel)]
    sm   <- sub_map(idx)
    pal  <- colorNumeric("YlGn", domain = c(0, 100), na.color = "#d9d9d9")
    labels <- paste0("<b>", lab, "</b><br>",
                     "Index value: ", round(d$index[r], 1), "<br>",
                     "Rank among picks: ", rk, " of ", length(sel), "<br>",
                     "National rank: ", d$rank_nat[r], " of ", nrow(d),
                     flag_html(nat$note[match(lab, nat$label)]))
    proxy %>%
      addPolygons(data = sm, group = "sel",
                  fillColor = pal(d$index[r]), fillOpacity = 0.95,
                  color = "#333", weight = 1.5,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#000",
                                                      bringToFront = TRUE)) %>%
      addLegend(pal = pal, values = c(0, 100), title = "Index (national)", position = "bottomright") %>%
      fitBounds(sm$range[1], sm$range[3], sm$range[2], sm$range[4], options = list(maxZoom = 7))
  })
  
  output$cmp_unmapped <- renderUI({
    sel  <- cmp_sel()
    miss <- if (compare_map_ok) setdiff(sel, nat_poly_label) else sel
    if (length(miss) == 0) return(NULL)
    p(em("Not shown on the map (no outline available, for example Alaska and Hawaii): ",
         paste(miss, collapse = "; "), ". They are still in the table and chart."))
  })
  
  output$cmp_table <- renderTable({
    d <- cmp_data()
    caps <- nat_caps[vapply(nat_caps, function(cp) !all(is.na(d[[cp]])), logical(1))]
    out <- data.frame(Rank = d$rank_sel, County = d$label, Index = round(d$index, 1),
                      `National rank` = paste0(d$rank_nat, " of ", nrow(nat)),
                      check.names = FALSE, stringsAsFactors = FALSE)
    for (cap in caps) out[[cap]] <- round(d[[cap]], 1)
    out
  })
  
  output$cmp_plot <- renderPlot({
    d <- cmp_data()
    caps <- nat_caps[vapply(nat_caps, function(cp) !all(is.na(d[[cp]])), logical(1))]
    shiny::validate(shiny::need(length(caps) > 0, "Not enough variables selected for any capital."))
    mat <- as.matrix(d[, c(caps, "index"), drop = FALSE])
    rownames(mat) <- d$label
    colnames(mat) <- c(caps, "Overall")
    par(mar = c(4, 4, 1, 1))
    barplot(mat, beside = TRUE, col = hcl.colors(nrow(mat), "Dark 3"), ylim = c(0, 100),
            ylab = "Score", legend.text = rownames(mat),
            args.legend = list(x = "topright", cex = 0.8, bty = "n"))
  })
  
  output$cmp_warn_ui <- renderUI({
    sel <- cmp_sel()
    k   <- nat$low[match(sel, nat$label)]
    if (length(sel) == 0 || !any(k, na.rm = TRUE)) return(NULL)
    tagList(h4("Data warnings for these counties"), tableOutput("cmp_warn_table"))
  })
  
  output$cmp_warn_table <- renderTable({
    sel <- cmp_sel()
    r   <- match(sel, nat$label)
    r   <- r[!is.na(r) & nat$low[r]]
    data.frame(County = nat$label[r], Warning = nat$note[r], stringsAsFactors = FALSE)
  })
  
  
  # County Lookup tab: find counties by capital score (national scores, same as Compare Counties)
  
  # the condition typed into one capital's bar: operator plus one or two numbers (NULL if a box is blank)
  lk_cond <- function(cap) {
    op <- input[[paste0("lk_op_", cap)]]
    if (is.null(op)) return(NULL)
    if (op == "between") {
      lo <- input[[paste0("lk_lo_", cap)]]; hi <- input[[paste0("lk_hi_", cap)]]
      if (is.null(lo) || is.null(hi) || is.na(lo) || is.na(hi)) return(NULL)
      list(op = op, a = min(lo, hi), b = max(lo, hi))     # fine if typed in the wrong order
    } else {
      v1 <- input[[paste0("lk_val_", cap)]]
      if (is.null(v1) || is.na(v1)) return(NULL)
      list(op = op, a = v1, b = NA_real_)
    }
  }
  
  # TRUE where a score meets the condition ("approximately" = within 5 points either way)
  lk_pass <- function(x, cond) {
    out <- switch(cond$op,
                  gt      = x > cond$a,
                  lt      = x < cond$a,
                  approx  = abs(x - cond$a) <= 5,
                  between = x >= cond$a & x <= cond$b)
    out[is.na(out)] <- FALSE
    out
  }
  
  lk_desc <- function(cond) {
    switch(cond$op,
           gt      = paste("greater than", cond$a),
           lt      = paste("less than", cond$a),
           approx  = paste0("approximately ", cond$a, " (within 5 points)"),
           between = paste("between", cond$a, "and", cond$b))
  }
  
  # every county that meets the conditions, best first
  lk_results <- reactive({
    caps <- capital_info$capital[capital_info$capital %in% input$lk_caps]   # same order as the bars
    shiny::validate(shiny::need(length(caps) > 0, "Choose at least one capital to start your search."))
    conds <- setNames(lapply(caps, lk_cond), caps)
    blank <- caps[vapply(conds, is.null, logical(1))]
    shiny::validate(shiny::need(length(blank) == 0,
                                paste("Type a score between 0 and 100 for:", paste(blank, collapse = ", "))))
    cs  <- nat_calc()
    bad <- caps[vapply(caps, function(cp) all(is.na(cs[[cp]])), logical(1))]
    shiny::validate(shiny::need(length(bad) == 0,
                                paste("Not enough variables are checked on the Capital Deep Dive tab for:",
                                      paste(bad, collapse = ", "))))
    mode <- if (is.null(input$lk_match)) "all" else input$lk_match
    pass <- vapply(caps, function(cp) lk_pass(cs[[cp]], conds[[cp]]), logical(nrow(cs)))
    pass <- matrix(pass, nrow = nrow(cs))
    keep <- if (mode == "any") rowSums(pass) > 0 else rowSums(pass) == length(caps)
    cs$sel_mean <- rowMeans(cs[, caps, drop = FALSE])
    d <- cs[keep, , drop = FALSE]
    d <- d[order(-d$sel_mean), , drop = FALSE]
    list(d = d, caps = caps, conds = conds, mode = mode, n_total = nrow(cs))
  })
  
  output$lk_summary <- renderUI({
    r <- lk_results()
    parts <- vapply(r$caps, function(cp) paste0(cp, " score ", lk_desc(r$conds[[cp]])), character(1))
    p(strong(format(nrow(r$d), big.mark = ","), " of ", format(r$n_total, big.mark = ","), " counties"),
      paste0(" match: ", paste(parts, collapse = if (r$mode == "any") " or " else " and "), "."))
  })
  
  # map: all counties gray, drawn once. Matching counties are colored on top.
  output$lk_map <- renderLeaflet({
    m <- leaflet(options = leafletOptions(attributionControl = FALSE,
                                          zoomControl = FALSE,
                                          dragging = FALSE,
                                          scrollWheelZoom = FALSE,
                                          doubleClickZoom = FALSE,
                                          touchZoom = FALSE,
                                          boxZoom = FALSE,
                                          keyboard = FALSE)) %>%
      fitBounds(-125, 24, -66.5, 50)
    if (compare_map_ok) {
      m <- m %>% addPolygons(data = nat_map, fillColor = "#d9d9d9", fillOpacity = 1,
                             color = "white", weight = 0.4,
                             options = pathOptions(interactive = FALSE))
    }
    m
  })
  
  # (waits for the tab to be opened so the map exists, like the Index Explorer map)
  observe({
    req(input$nav == "County Lookup")
    proxy <- leafletProxy("lk_map") %>% clearGroup("sel") %>% clearControls()
    r     <- tryCatch(lk_results(), error = function(e) NULL)
    idx   <- if (!is.null(r) && compare_map_ok) which(nat_poly_label %in% r$d$label) else integer(0)
    if (length(idx) == 0) {
      proxy %>% fitBounds(-125, 24, -66.5, 50)
      return(invisible(NULL))
    }
    d   <- r$d
    lab <- nat_poly_label[idx]
    k   <- match(lab, d$label)
    sm  <- sub_map(idx)
    sc_txt <- vapply(k, function(j) {
      paste0(r$caps, " score: ", round(unlist(d[j, r$caps]), 1), collapse = "<br>")
    }, character(1))
    labels <- paste0("<b>", lab, "</b><br>", sc_txt,
                     flag_html(nat$note[match(lab, nat$label)]))
    proxy %>%
      addPolygons(data = sm, group = "sel",
                  fillColor = "#2e7d6b", fillOpacity = 0.9,      # one highlight color, no legend
                  color = "white", weight = 0.6,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#000",
                                                      bringToFront = TRUE)) %>%
      fitBounds(sm$range[1], sm$range[3], sm$range[2], sm$range[4], options = list(maxZoom = 7))
  })
  
  output$lk_unmapped <- renderUI({
    r <- tryCatch(lk_results(), error = function(e) NULL)
    if (is.null(r)) return(NULL)
    miss <- if (compare_map_ok) setdiff(r$d$label, nat_poly_label) else r$d$label
    if (length(miss) == 0) return(NULL)
    p(em(length(miss), " matching ", if (length(miss) == 1) "county is" else "counties are",
         " not shown on the map (no outline available, for example Alaska and Hawaii) but ",
         if (length(miss) == 1) "is" else "are", " in the table below."))
  })
  
  output$lk_table_ui <- renderUI({
    r <- tryCatch(lk_results(), error = function(e) NULL)
    if (is.null(r) || nrow(r$d) == 0) return(NULL)
    tagList(h4("Matching counties"),
            p(em("The table starts sorted by the average of the selected capitals' scores, highest first. Click a column",
                 " heading to sort by it (click again to reverse), type in the search box to filter by county, state, or",
                 " warning, and use the buttons to download what you see. All scores are national (0-100).")),
            p(em(HTML("&#9888;"), " in the Warning column means that county's data has a caveat: a small sample, or an",
                 " estimated or adjusted value. Hover over it to see what. More under \"Understand data warnings\" on the ",
                 actionLink("lk_go_home", "Home page"), ".")),
            DT::DTOutput("lk_table"))
  })
  
  observeEvent(input$lk_go_home, updateNavbarPage(session, "nav", selected = "Home"))
  
  # Results table: search box, click-to-sort headings, and CSV / Excel / PDF downloads.
  # (server = FALSE sends every row to the browser, so search, sorting, and downloads cover all matches)
  output$lk_table <- DT::renderDT({
    d   <- lk_results()$d
    i   <- match(d$label, nat$label)
    out <- data.frame(County = htmltools::htmlEscape(sub(", [^,]+$", "", d$label)),
                      State  = htmltools::htmlEscape(sub("^.*, ", "", d$label)),
                      stringsAsFactors = FALSE)
    for (cap in nat_caps) out[[cap]] <- round(d[[cap]], 1)
    # the Warning cell shows the county's note when you hover over it
    tip <- htmltools::htmlEscape(gsub("; ", "\n", nat$note[i], fixed = TRUE), attribute = TRUE)
    out$Warning <- ifelse(nat$low[i],
                          paste0("<span title=\"", tip, "\" style=\"cursor:help; color:#b45309; ",
                                 "border-bottom:1px dotted #b45309;\">&#9888; Yes</span>"),
                          "")
    # the note as plain text: hidden on screen, but searchable and included in the CSV / Excel downloads
    out[["Warning details"]] <- htmltools::htmlEscape(nat$note[i])
    n <- ncol(out)
    DT::datatable(
      out, rownames = FALSE, escape = FALSE, extensions = "Buttons", class = "compact stripe hover",
      options = list(
        dom = "Bfrtip", pageLength = 25, order = list(),     # order = list(): keep best-first until a heading is clicked
        columnDefs = list(list(targets = n - 1, visible = FALSE)),
        buttons = list(
          list(extend = "csv",   text = "Download CSV",   filename = "county_lookup",
               exportOptions = list(columns = 0:(n - 1))),
          list(extend = "excel", text = "Download Excel", filename = "county_lookup",
               title = "County Lookup results", exportOptions = list(columns = 0:(n - 1))),
          list(extend = "csv",   text = "Download TXT",   filename = "county_lookup",   # tab-separated text file
               extension = ".txt", fieldSeparator = "\t",
               exportOptions = list(columns = 0:(n - 1)))
        )
      )
    )
  }, server = FALSE)
}

shinyApp(ui, server)