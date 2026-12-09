# Conservation designations and invasive-species screening of historical records.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
output_dir <- "outputs/desk_based"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Install required packages if necessary
packages <- c("dplyr", "readxl", "tidyr")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(dplyr)
library(readxl)
library(tidyr)

# Input: North_Hill_Record.csv (repository-relative path)
data_dir <- "data/raw/desk_based"

# Import the NBN Atlas occurrence data
north <- read.csv(
  file.path(data_dir, "North_Hill_Record.csv"),
  check.names = FALSE,
  colClasses = "character"
)

south <- read.csv(
  file.path(data_dir, "South_Hill_Record.csv"),
  check.names = FALSE,
  colClasses = "character"
)

north$Hillside <- "North Hill"
south$Hillside <- "South Hill"

nbn_raw <- bind_rows(north, south)

# Retain historical presence records
nbn_clean <- nbn_raw %>%
  mutate(
    Record_year = as.integer(Year),
    Record_date = as.Date(`Event Date`, format = "%Y-%m-%d"),
    Uncertainty_m = as.numeric(`Coordinate Uncertainty (m)`)
  ) %>%
  filter(
    toupper(`Occurrence status`) == "PRESENT",
    Record_year < 2026 |
      (!is.na(Record_date) &
         Record_date < as.Date("2026-09-13"))
  ) %>%
  distinct(Hillside, `NBN Atlas record ID`, .keep_all = TRUE)

# Check historical record numbers
nbn_clean %>%
  count(Hillside)

# Retain species-level identifications
nbn_species <- nbn_clean %>%
  filter(
    tolower(`Taxon Rank`) == "species",
    !is.na(`Species ID (TVK)`),
    `Species ID (TVK)` != ""
  )

# Function for standardising names before matching
name_key <- function(x) {
  tolower(gsub("\\s+", " ", trimws(x)))
}

# Summarise historical records for each species
species_summary <- nbn_species %>%
  group_by(Hillside, `Species ID (TVK)`) %>%
  summarise(
    Scientific_name = first(`Scientific name`),
    Common_name = first(`Common name`),
    Records = n(),
    Earliest_year = min(Record_year, na.rm = TRUE),
    Latest_year = max(Record_year, na.rm = TRUE),
    Best_precision_m = if (all(is.na(Uncertainty_m))) {
      NA_real_
    } else {
      min(Uncertainty_m, na.rm = TRUE)
    },
    Records_within_100m_precision =
      sum(Uncertainty_m <= 100, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Name_key = name_key(Scientific_name))

# Check species numbers
species_summary %>%
  count(Hillside)









# Import the revised Scottish Biodiversity List
sbl_raw <- read_excel(
  "data/raw/desk_based/Scottish2BList2Brevised2B2529.xlsx",
  sheet = "SBL - Species",
  skip = 2
)

# Expand species names listed together in assemblages
expand_names <- function(x) {
  
  parts <- trimws(strsplit(x, ",", fixed = TRUE)[[1]])
  genus <- ""
  
  for (i in seq_along(parts)) {
    
    parts[i] <- sub("\\.$", "", parts[i])
    
    # Expand abbreviated genus names
    if (grepl("^[A-Z]\\. ", parts[i])) {
      
      if (startsWith(genus, substr(parts[i], 1, 1))) {
        parts[i] <- sub("^[A-Z]\\.", genus, parts[i])
      }
      
    } else {
      genus <- sub(" .*", "", parts[i])
    }
  }
  
  # Remove parenthetical synonym annotations
  parts <- sub("\\s*\\(=.*$", "", parts)
  
  trimws(parts)
}

# Prepare names for matching
sbl <- sbl_raw %>%
  filter(!is.na(`Scientific name`)) %>%
  transmute(
    SBL_entry = `Common name`,
    SBL_scientific_name = `Scientific name`,
    SBL_taxonomic_group = `Taxonomic group`,
    SBL_domain = `Geographic domain`
  ) %>%
  rowwise() %>%
  mutate(
    Matched_name = list(expand_names(SBL_scientific_name))
  ) %>%
  ungroup() %>%
  unnest(Matched_name) %>%
  mutate(
    Name_key = name_key(Matched_name),
    Entry_type = ifelse(
      grepl("assemblage", SBL_entry, ignore.case = TRUE),
      "Assemblage member",
      "Species entry"
    )
  )


# Correct scientific-name spelling discrepancies
# identified in the original SBL reference workbook

sbl <- sbl %>%
  mutate(
    Matched_name = case_when(
      Matched_name == "Saxicola ruberta" ~ "Saxicola rubetra",
      Matched_name == "Aeshnea juncea" ~ "Aeshna juncea",
      TRUE ~ Matched_name
    ),
    Name_key = name_key(Matched_name)
  )

# Match historical species against the revised SBL
sbl_matches <- species_summary %>%
  inner_join(sbl, by = "Name_key",
             relationship = "many-to-many") %>%
  arrange(Hillside, Scientific_name)

# View matched species
View(sbl_matches)

# Count candidate SBL matches per hillside
sbl_matches %>%
  group_by(Hillside) %>%
  summarise(
    SBL_candidate_species = n_distinct(`Species ID (TVK)`)
  )

# Export the results
write.csv(
  sbl_matches,
  file.path(output_dir, "NBN_SBL_matches_2.csv"),
  row.names = FALSE
)







# Import the JNCC Master List
jncc_raw <- read_excel(
  "data/raw/desk_based/taxon-designations-20260609.xlsx",
  sheet = "Master List",
  skip = 1
)

# Input: relevant conservation categories (repository-relative path)
jncc <- jncc_raw %>%
  transmute(
    TVK = as.character(`Recommended taxon version`),
    JNCC_name = `Recommended taxon name`,
    Reporting_category = `Reporting category`,
    Designation = Designation,
    Source = Source,
    Source_URL = `URL source`,
    Comments = Comments
  ) %>%
  mutate(
    Conservation_group = case_when(
      
      Reporting_category ==
        "Red listing based on 2001 IUCN guidelines" &
        Designation %in% c(
          "Critically Endangered",
          "Endangered",
          "Vulnerable",
          "Near Threatened"
        ) &
        !grepl("England|Wales|Northern Ireland",
               Source, ignore.case = TRUE) ~ "Regional IUCN Red List",
      
      Reporting_category == "Global Red list status" &
        Designation %in% c(
          "Critically Endangered",
          "Endangered",
          "Vulnerable",
          "Near Threatened"
        ) ~ "Global IUCN Red List",
      
      grepl("Red data categories.*birds",
            Reporting_category) ~ "Birds of Conservation Concern",
      
      grepl("^Rare and scarce species",
            Reporting_category) ~ "National rarity",
      
      Reporting_category ==
        "Wildlife and Countryside Act 1981" ~
        "WCA protection screening",
      
      Reporting_category == "Habitats Directive" ~
        "Habitats Directive screening",
      
      Reporting_category == "Protection of Badgers Act" ~
        "Badger protection screening",
      
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    !is.na(Conservation_group),
    !is.na(TVK),
    TVK != ""
  ) %>%
  distinct()

# Match using taxon version keys
jncc_matches <- species_summary %>%
  inner_join(
    jncc,
    by = c("Species ID (TVK)" = "TVK"),
    relationship = "many-to-many"
  ) %>%
  arrange(Hillside, Conservation_group, Scientific_name)

# Inspect the results
View(jncc_matches)

# Summarise designations without double-counting species
jncc_summary <- jncc_matches %>%
  group_by(Hillside, Conservation_group) %>%
  summarise(
    Number_of_species = n_distinct(`Species ID (TVK)`),
    .groups = "drop"
  )

print(jncc_summary, n = Inf)

# Export detailed matches
write.csv(
  jncc_matches,
  file.path(output_dir, "NBN_JNCC_matches.csv"),
  row.names = FALSE
)







# Import area report invasive species lists
north_invasive <- read.csv(
  "data/raw/desk_based/North hill invasive.txt",
  check.names = FALSE
)

south_invasive <- read.csv(
  "data/raw/desk_based/South hill invasive.txt",
  check.names = FALSE
)

north_invasive$Hillside <- "North Hill"
south_invasive$Hillside <- "South Hill"

# Combine candidate species lists
invasive_candidates <- bind_rows(
  north_invasive,
  south_invasive
) %>%
  separate(
    LSID,
    into = c(
      "LSID_name",
      "TVK",
      "LSID_common",
      "LSID_kingdom",
      "LSID_family"
    ),
    sep = "\\|",
    extra = "merge",
    fill = "right"
  ) %>%
  transmute(
    Hillside,
    TVK,
    Candidate_name = `Species Name`,
    Candidate_common_name = `Vernacular Name`,
    Area_report_records = `Number of records`,
    Invasive_listing = Invasive
  )

# Match against verified historical species records
invasive_matches <- invasive_candidates %>%
  left_join(
    species_summary,
    by = c(
      "Hillside",
      "TVK" = "Species ID (TVK)"
    )
  ) %>%
  mutate(
    Historical_records = coalesce(Records, 0L),
    Matching_status = ifelse(
      Historical_records > 0,
      "Matched historical records",
      "No matching historical records"
    )
  ) %>%
  select(
    Hillside,
    Candidate_name,
    Candidate_common_name,
    TVK,
    Area_report_records,
    Historical_records,
    Earliest_year,
    Latest_year,
    Best_precision_m,
    Records_within_100m_precision,
    Invasive_listing,
    Matching_status
  ) %>%
  arrange(Hillside, Candidate_name)

View(invasive_matches)

# Summarise candidate matches
invasive_matches %>%
  group_by(Hillside, Matching_status) %>%
  summarise(
    Number_of_species = n_distinct(TVK),
    .groups = "drop"
  )

# Export results
write.csv(
  invasive_matches,
  file.path(output_dir, "NBN_invasive_screen.csv"),
  row.names = FALSE
)









# Summarise Scottish Biodiversity List matches
sbl_summary <- sbl_matches %>%
  group_by(Hillside) %>%
  summarise(
    Number_of_species = n_distinct(`Species ID (TVK)`),
    .groups = "drop"
  ) %>%
  mutate(
    Conservation_group = "Revised SBL candidate matches"
  )

# Summarise invasive species screening
invasive_summary <- invasive_matches %>%
  filter(Historical_records > 0) %>%
  group_by(Hillside) %>%
  summarise(
    Number_of_species = n_distinct(TVK),
    .groups = "drop"
  ) %>%
  mutate(
    Conservation_group = "Invasive species screen matches"
  )

# Combine summaries
conservation_summary <- bind_rows(
  sbl_summary,
  jncc_summary,
  invasive_summary
) %>%
  complete(
    Hillside,
    Conservation_group,
    fill = list(Number_of_species = 0)
  ) %>%
  pivot_wider(
    names_from = Hillside,
    values_from = Number_of_species,
    values_fill = 0
  ) %>%
  arrange(Conservation_group)

View(conservation_summary)

write.csv(
  conservation_summary,
  file.path(output_dir, "NBN_conservation_summary.csv"),
  row.names = FALSE
)