# Community Capitals Index - Shiny app (multi-state)

library(shiny)
library(leaflet)
library(maps)

set.seed(67)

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
  "First principal component of the variables.",
  "First principal component of the variables.",
  "First principal component of the variables.",
  "First principal component of the variables."
)

var_info <- data.frame(
  capital = c(rep("Financial", 4),
              rep("Built", 9),
              rep("Political", 3),
              rep("Social", 6),
              rep("Natural", 3),
              rep("Human", 7),
              rep("Cultural", 6)),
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
    "Average Political Contribution ($, log)",
    
    # Social
    "Homeownership rate",
    "Share born in state of residence",
    "Share of households in home since before 2000",
    "Share family households",
    "Membership associations per 1,000 people",
    "Nonprofits per 1,000 people",
    
    # Natural
    "Share of area that is water",
    "Farmland as share of land area",
    "Crop sales per farm acre",
    
    # Human
    "Share with bachelor's degree or higher",
    "Share with high school diploma or higher",
    "Labor force participation rate",
    "Share of civilian labor force employed",
    "Share of population aged 18-64",
    "Share of 16-19 year olds who dropped out",
    "Share uninsured",
    
    # Cultural
    "Racial/ethnic fractionalization",
    "Share foreign born",
    "Share of workers in arts, design, entertainment & media",
    "Share of workers in management, business, science & arts",
    "Museums & historical sites per 10,000 people",
    "Performing arts companies & independent artists per 10,000 people"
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
    "2024 FEC Campaign Finance Data; Census ACS Households",
    
    # Social
    "Census ACS 2024",
    "Census ACS 2024",
    "Census ACS 2024",
    "Census ACS 2024",
    "Census County Business Patterns 2023",
    "IRS Exempt Organizations Business Master File; Census ZCTA-county file 2020",
    
    # Natural
    "Census county area 2024",
    "USDA NASS Census of Agriculture 2022; Census county area 2024",
    "USDA NASS Census of Agriculture 2022",
    
    # Human
    rep("Census ACS 2024", 7),
    
    # Cultural
    "Census ACS 2024",
    "Census ACS 2024",
    "Census ACS 2024",
    "Census ACS 2024",
    "Census County Business Patterns 2023",
    "Census County Business Patterns 2023"
  ),
  stringsAsFactors = FALSE
)

# How each county_capitals_2024.csv variable was built from the raw files
var_info$definition <- ""
var_info$definition[match(c(
  "Homeownership rate",
  "Share born in state of residence",
  "Share of households in home since before 2000",
  "Share family households",
  "Membership associations per 1,000 people",
  "Nonprofits per 1,000 people",
  "Share of area that is water",
  "Farmland as share of land area",
  "Crop sales per farm acre",
  "Share with bachelor's degree or higher",
  "Share with high school diploma or higher",
  "Labor force participation rate",
  "Share of civilian labor force employed",
  "Share of population aged 18-64",
  "Share of 16-19 year olds who dropped out",
  "Share uninsured",
  "Racial/ethnic fractionalization",
  "Share foreign born",
  "Share of workers in arts, design, entertainment & media",
  "Share of workers in management, business, science & arts",
  "Museums & historical sites per 10,000 people",
  "Performing arts companies & independent artists per 10,000 people"
), var_info$variable)] <- c(
  "Owner-occupied / all occupied housing units",
  "Residents born in their current state / total population",
  "Households that moved in before 2000 / all households",
  "Family households / all households",
  "Establishments in NAICS 813110, 813410, 813910, 813920, 813930, 713910, 713940, 713950, 711211 / population x 1,000",
  "IRS-registered nonprofits (assigned to counties by ZIP code) / population x 1,000",
  "Water area / (land + water area)",
  "Farm acres / county land acres",
  "Crop sales / farm acres",
  "Adults 25+ with a bachelor's or higher / adults 25+",
  "Adults 25+ with a high school diploma or higher / adults 25+",
  "In labor force / population 16+",
  "Employed / civilian labor force",
  "Population aged 18-64 / total population",
  "Teens 16-19 not enrolled and without a diploma / teens 16-19",
  "People without health insurance / civilian noninstitutionalized population",
  "1 - sum of squared shares across 8 race/ethnicity groups",
  "Foreign-born residents / total population",
  "Arts, design, entertainment, sports & media workers / employed civilians 16+",
  "Management, business, science & arts workers / employed civilians 16+",
  "Establishments in NAICS 712110 (museums) + 712120 (historical sites) / population x 10,000",
  "Establishments in NAICS 711110, 711130 (theater, music groups) + 711510 (independent artists) / population x 10,000"
)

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

# Data files

# The app looks for each CSV in these places, in order. Add your own folder if needed.
find_file <- function(name) {
  Filter(file.exists, c(name,                                  # working directory / app folder
                        file.path("~/Desktop/STAT 711", name),
                        file.path("~/Desktop", name),
                        file.path("~/Downloads", name)))[1]
}

# 1) One CSV with every county: Financial, Built, and Political capitals
data_file <- find_file("big2_fixed.csv")
if (is.na(data_file)) {
  stop("Can't find big2_fixed.csv. Working directory is: ", getwd(),
       "\nPut the CSV there, or add its folder to find_file().")
}

# quote = "\"" matters: names like O'Brien and Prince George's contain apostrophes,
# which read.csv would otherwise treat as the start of a quoted string.
read_big <- function(f) {
  read.csv(f, check.names = FALSE, stringsAsFactors = FALSE,
           quote = "\"", encoding = "UTF-8", na.strings = c("NA", "", "-"))
}
big <- read_big(data_file)

# App variable name -> column name in big2_fixed.csv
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
short_label <- function(v) {
  s <- ifelse(v %in% names(short_names), unname(short_names[v]), strtrim(v, 26))
  ifelse(v %in% reverse_vars, paste0(s, " (reversed)"), s)
}

# 2) county_capitals_2024.csv (every state, with "state" and "county" columns):
#    Social, Natural, Human, and Cultural capitals. If the file isn't found, those
#    four capitals fall back to fake data so the app still runs.
cc_file <- find_file("county_capitals_2024.csv")
have_cc <- !is.na(cc_file)

# App variable name -> column name in county_capitals_2024.csv
cc_col_map <- list(
  Social = c(
    "Homeownership rate"               = "homeown",
    "Share born in state of residence" = "native_state",
    "Share of households in home since before 2000"        = "longterm_res",
    "Share family households"          = "family_hh",
    "Membership associations per 1,000 people"    = "associations_per1k",
    "Nonprofits per 1,000 people"      = "nonprofits_per1k"
  ),
  Natural = c(
    "Share of area that is water" = "water_share",
    "Farmland as share of land area"      = "farm_land_share",
    "Crop sales per farm acre"         = "crop_sales_per_acre"
  ),
  Human = c(
    "Share with bachelor's degree or higher"   = "bach_plus",
    "Share with high school diploma or higher" = "hs_or_higher",
    "Labor force participation rate"           = "lfp",
    "Share of civilian labor force employed"            = "employed",
    "Share of population aged 18-64"           = "pop_18_64",
    "Share of 16-19 year olds who dropped out" = "dropout_16_19",
    "Share uninsured"                          = "uninsured"
  ),
  Cultural = c(
    "Racial/ethnic fractionalization"                        = "ethnic_frac",
    "Share foreign born"                              = "foreign_born",
    "Share of workers in arts, design, entertainment & media"                        = "arts_workers",
    "Share of workers in management, business, science & arts"                   = "creative_occ",
    "Museums & historical sites per 10,000 people"                       = "museums_per10k",
    "Performing arts companies & independent artists per 10,000 people" = "perf_arts_per10k"
  )
)

cc_map_flat  <- setNames(unlist(cc_col_map, use.names = FALSE),
                        unlist(lapply(cc_col_map, names), use.names = FALSE))
real_vars_big <- names(col_map)
real_vars_cc  <- unlist(lapply(cc_col_map, names), use.names = FALSE)
real_vars     <- if (have_cc) c(real_vars_big, real_vars_cc) else real_vars_big

# big2_fixed.csv has County as "Autauga County, Alabama": the state is the part after the comma
big$State <- sub("^.*, ", "", big$County)

# every variable in var_info needs a column mapping
stopifnot(setequal(names(col_map), var_info$variable[var_info$capital %in% c("Financial", "Built", "Political")]),
          setequal(real_vars_cc,  var_info$variable[!var_info$capital %in% c("Financial", "Built", "Political")]),
          all(c("County", "State", col_map, "num_households", "median_hh_income",
              "low_reliability", "data_quality_note") %in% names(big)))

for (col in col_map) big[[col]] <- suppressWarnings(as.numeric(big[[col]]))

# No count variables are zero-filled any more: big2_fixed.csv has no missing values
# (every variable is per household and was cleaned before it got here).
count_vars <- character(0)

# Turnout in big2_fixed.csv is already adjusted for small counties and capped at 100 (percent, not a fraction)

if (have_cc) {
  cc <- read_big(cc_file)
  names(cc)[tolower(names(cc)) == "county"] <- "county"
  names(cc)[tolower(names(cc)) == "state"]  <- "state"
  cc_cols <- unlist(cc_col_map, use.names = FALSE)
  if (!all(c("state", "county") %in% names(cc)) || !all(cc_cols %in% names(cc))) {
    stop("county_capitals_2024.csv is missing: ",
         paste(setdiff(c("state", "county", cc_cols), names(cc)), collapse = ", "))
  }
  for (col in cc_cols) cc[[col]] <- suppressWarnings(as.numeric(cc[[col]]))
}

# Matching counties across the CSVs and the map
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
if (have_cc) {
  cc$state_key  <- tolower(trimws(cc$state))
  cc$county_key <- norm_name(cc$county)
}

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
  
  # Real data sources for these counties, rows lined up with cty
  srcs <- list(big = list(rows = r_use, map = col_map, counts = count_vars))
  if (have_cc) {
    cc_rows <- cc[cc$state_key == key, , drop = FALSE]
    srcs$cc <- list(rows   = cc_rows[match(r_use$county_key, cc_rows$county_key), , drop = FALSE],
                    map    = cc_map_flat,
                    counts = character(0))
  }
  
  # Fake data for every variable first (only the Social/Natural/Human/Cultural
  # variables stay fake, and only if county_capitals_2024.csv wasn't found)
  dat <- data.frame(county = cty)
  for (v in var_info$variable) {
    dat[[v]] <- round(rnorm(length(cty), mean = 50, sd = 10), 1)
  }
  
  # Real data over the top.
  # Blank counts become 0; other blanks get the state median so PCA can run.
  # A variable that is blank for the whole state (or has no spread) can't be
  # scored, so it is marked unusable.
  unusable  <- character(0)
  n_imputed <- 0
  if (length(cty) > 0) {
    for (src in srcs) {
      for (v in names(src$map)) {
        x    <- src$rows[[ src$map[[v]] ]]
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
  if (have_cc) {
    cr <- srcs$cc$rows
    info <- data.frame(
      County                     = cty,
      Households                 = fmt_n(r_use[["num_households"]]),
      `Homeownership (%)`        = round(100 * cr[[ cc_col_map$Social[["Homeownership rate"]] ]], 1),
      `Bachelor's or higher (%)` = round(100 * cr[[ cc_col_map$Human[["Share with bachelor's degree or higher"]] ]], 1),
      `Uninsured (%)`            = round(100 * cr[[ cc_col_map$Human[["Share uninsured"]] ]], 1),
      check.names = FALSE
    )
  } else {
    info <- data.frame(
      County                     = cty,
      Households                 = fmt_n(r_use[["num_households"]]),
      `Median household income`  = fmt_n(r_use[["median_hh_income"]]),
      `Voter turnout (%)`        = round(r_use[["voter_turnout_pct"]], 1),
      `Smartphone households (%)` = round(r_use[["pct_hh_with_smartphone"]], 1),
      check.names = FALSE
    )
  }
  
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
  100 * (x - min(x)) / (max(x) - min(x))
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
if (have_cc) {
  cc_idx <- match(paste(big$state_key, big$county_key, sep = "|"),
                  paste(cc$state_key,  cc$county_key,  sep = "|"))
  for (v in names(cc_map_flat)) {
    x  <- cc[[ cc_map_flat[[v]] ]][cc_idx]
    sm <- ave(x, big$state_key, FUN = function(z) median(z, na.rm = TRUE))   # state median first
    x[is.na(x)] <- sm[is.na(x)]
    nat_dat[[v]] <- x
  }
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

# Without county_capitals_2024.csv the other four capitals are fake and random per state,
# so they can't be compared across states
nat_caps <- if (have_cc) capital_info$capital else c("Financial", "Built", "Political")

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

nat_choices <- setNames(c("", sort(nat$label)), c("Type to search...", sort(nat$label)))

# UI

ui <- navbarPage(
  "Community Capitals",
  
  # Index explorer
  tabPanel("Index Explorer",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               h3(textOutput("header_title", inline = TRUE)),
               p("Adjust the weights for each capital on the left to see how the overall index changes across counties.
        Hover over a county to see its index value and ranking. See the Cover Page tab for more about the project."),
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
                       plotOutput("contrib_plot", height = 300),
                       tableOutput("var_table"),
                       h4(textOutput("county_plot_title", inline = TRUE)),
                       plotOutput("county_plot", height = 300),
                       
                       h4(textOutput("biplot_title", inline = TRUE)),
                       p(em("The counties picked here only mark positions on this plot. They do not change any score,
                            map, ranking, or the PCA itself (it always uses every county in the state).")),
                       fluidRow(
                         column(9, selectizeInput("bp_counties", "Counties to show", choices = NULL,
                                                  multiple = TRUE, width = "100%",
                                                  options = list(maxItems = 8,
                                                                 placeholder = "Search for counties..."))),
                         column(3, br(), actionButton("bp_random", "Pick 5 random counties"))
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
               h3("Compare Counties"),
               p("Pick any counties, in any state, and only those counties are colored on the map. Scores on this tab
        come from one national PCA (all counties together, rescaled 0-100), so they are comparable across state
        lines. They will differ from the within-state scores on the Index Explorer."),
               p(em(textOutput("cmp_note", inline = TRUE)))
           ),
           fluidRow(
             column(4,
                    wellPanel(
                      h4("Counties to compare"),
                      selectInput("n_cmp", "How many counties?", choices = 2:8, selected = 3),
                      actionButton("cmp_setup", "Set up counties"),
                      br(), br(),
                      uiOutput("cmp_pickers")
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
  # Cover page
  tabPanel("About",
           fluidRow(
             column(10, offset = 1,
                    h2("About the Project"),
                    p("The Community Capitals Framework describes communities through seven types of capital:
          natural, cultural, human, social, political, financial, and built. This project reviews
          quantitative approaches to measuring the framework (Schmitt, Ringwood & Watson, Mueller,
          Cruz, Taylor) and tests whether a standardized community capitals index is feasible for
          planning and evaluation, using 2020-2024 county data. Financial, Built, and Political capitals
          use big2_fixed.csv; Social, Natural, Human, and Cultural capitals use county_capitals_2024.csv.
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
    # names from big2_fixed.csv already end in "County", "Parish", etc.; only bare map names get one added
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
  
  # the selected state's counties, map, and data
  sel_state <- reactive({ state_data[[req(input$state)]] })
  
  output$header_title <- renderText({
    paste("Community Capitals Index for", sel_state()$name, "Counties")
  })
  
  output$data_note <- renderText({
    st  <- sel_state()
    msg <- if (have_cc) {
      "All seven capitals use real county data."
    } else {
      paste("Financial, Built, and Political data are real; Social, Natural, Human, and",
            "Cultural use fake data (county_capitals_2024.csv was not found).")
    }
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
  
  observe({
    rng <- sel_state()$map$range
    leafletProxy("map") %>% fitBounds(rng[1], rng[3], rng[2], rng[4])
  })
  
  # map: county colors and labels, redrawn when the state or index changes
  observe({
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
                         selected = sample(cty, min(5, length(cty))))
  })
  
  observeEvent(input$bp_random, {
    cty <- sel_state()$counties
    updateSelectizeInput(session, "bp_counties", selected = sample(cty, min(5, length(cty))))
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
    
    par(mar = c(4.5, 4.5, 1, 1))
    plot(pc1, pc2, type = "n", xlim = xl, ylim = yl, bty = "l",
         xlab = sprintf("PC1: the capital score (%.0f%% of variance)", ve[1]),
         ylab = sprintf("PC2: second pattern, not scored (%.0f%%)", ve[2]))
    abline(h = 0, v = 0, col = "grey88")
    points(pc1, pc2, pch = 16, col = adjustcolor("grey50", 0.35), cex = 0.9)
    arrows(0, 0, ax, ay, length = 0.08, col = "#2e7d6b", lwd = 1.5)
    text(ax * 1.05, ay * 1.05, labels = short_label(fit$vars),
         pos = ifelse(ax >= 0, 4, 2), col = "#1b5e4f", font = 2,
         cex = if (length(fit$vars) > 6) 0.7 else 0.85)
    if (length(i) > 0) {
      points(pc1[i], pc2[i], pch = 21, bg = cols, col = "black", cex = 2.2)
      text(pc1[i], pc2[i], labels = pick, pos = 3, font = 2, cex = 0.85)
    }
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
    if (have_cc) {
      "All seven capitals use real county data."
    } else {
      paste("Only Financial, Built, and Political are scored here: the other four capitals need",
            "county_capitals_2024.csv, otherwise they are random and can't be compared across states.")
    }
  })
  
  # "Set up counties" decides how many pickers to show
  n_cmp_active <- reactiveVal(0L)
  observeEvent(input$cmp_setup, { n_cmp_active(as.integer(input$n_cmp)) })
  
  output$cmp_pickers <- renderUI({
    n <- n_cmp_active()
    if (n == 0) return(p(em("Choose how many counties to compare, then press Set up counties.")))
    lapply(seq_len(n), function(i) {
      id   <- paste0("cmp_", i)
      prev <- isolate(input[[id]])                 # keep earlier picks if the boxes are rebuilt
      if (is.null(prev)) prev <- ""
      selectizeInput(id, paste("County", i), choices = nat_choices, selected = prev,
                     options = list(maxOptions = 100))
    })
  })
  
  # the counties currently picked (blank boxes ignored, repeats dropped)
  cmp_sel <- reactive({
    n <- n_cmp_active()
    if (n == 0) return(character(0))
    v <- vapply(seq_len(n), function(i) {
      x <- input[[paste0("cmp_", i)]]
      if (is.null(x) || length(x) == 0) "" else x[1]
    }, character(1))
    unique(v[v != ""])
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
      cs$index <- as.numeric(as.matrix(cs[, ok, drop = FALSE]) %*% w_ok)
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
}

shinyApp(ui, server)