# Historical NBN occurrence records: filtering, richness and spatial uncertainty.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
output_dir <- "outputs/desk_based"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)


# 01_NBN_Atlas_analysis.R
# Historical ecological records from NBN Atlas
# Study sites: North Hill and South Hill, Lochranza, Arran

# Input: North_Hill_Record.csv (repository-relative path)
north <- read.csv(
  "data/raw/desk_based/North_Hill_Record.csv",
  check.names = FALSE,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

# Input: South_Hill_Record.csv (repository-relative path)
south <- read.csv(
  "data/raw/desk_based/South_Hill_Record.csv",
  check.names = FALSE,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

# Assign hillside labels
north$Hillside <- "North Hill"
south$Hillside <- "South Hill"

# Combine datasets
nbn_raw <- rbind(north, south)

# Check the imported data
dim(nbn_raw)
table(nbn_raw$Hillside)
names(nbn_raw)




# Convert date and year columns
nbn_raw$Record_year <- as.integer(nbn_raw$Year)

nbn_raw$Record_date <- as.Date(
  nbn_raw$`Event Date`,
  format = "%Y-%m-%d"
)

# Retain records before the field course
historical <- with(
  nbn_raw,
  Record_year < 2026 |
    (Record_year == 2026 &
       !is.na(Record_date) &
       Record_date < as.Date("2026-09-13"))
)

# Retain historical presence records
nbn_clean <- nbn_raw[
  which(historical &
          nbn_raw$`Occurrence status` == "PRESENT"),
]

# Remove duplicate records within each hillside
nbn_clean <- nbn_clean[
  !duplicated(
    nbn_clean[c("Hillside", "NBN Atlas record ID")]
  ),
]

# Check the cleaned dataset
table(nbn_clean$Hillside)

# Check the number of records removed
nrow(nbn_raw) - nrow(nbn_clean)







# Convert coordinate uncertainty to numeric
nbn_clean$Uncertainty_m <- as.numeric(
  nbn_clean$`Coordinate Uncertainty (m)`
)

# Classify the spatial uncertainty
nbn_clean$Precision <- cut(
  nbn_clean$Uncertainty_m,
  breaks = c(-Inf, 100, 1000, Inf),
  labels = c(
    "100 m or less",
    "Over 100 to 1000 m",
    "Over 1000 m"
  )
)

# Count records within each precision category
precision_counts <- table(
  nbn_clean$Hillside,
  nbn_clean$Precision,
  useNA = "ifany"
)

print(precision_counts)

# Calculate percentages within each hillside
precision_percent <- round(
  prop.table(precision_counts, margin = 1) * 100,
  1
)

print(precision_percent)







# Create mutually exclusive taxonomic groups
nbn_clean$Taxonomic_group <- "Other taxa"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Kingdom == "Plantae")
] <- "Plants"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Kingdom == "Fungi")
] <- "Fungi (including lichens)"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Kingdom == "Animalia")
] <- "Other animals"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Class == "Aves")
] <- "Birds"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Class == "Mammalia")
] <- "Mammals"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Class == "Insecta")
] <- "Insects"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Class == "Amphibia")
] <- "Amphibians"

nbn_clean$Taxonomic_group[
  which(nbn_clean$Class == "Actinopterygii")
] <- "Fish"

# Check occurrence records by taxonomic group
table(
  nbn_clean$Taxonomic_group,
  nbn_clean$Hillside
)





# Input: species-level records (repository-relative path)
nbn_species <- nbn_clean[
  which(nbn_clean$`Taxon Rank` == "species"),
]

# Retain one record for each species per hillside
# Use the NBN taxon identifier to identify unique species
species_unique <- nbn_species[
  !duplicated(
    nbn_species[c("Hillside", "Species ID (TVK)")]
  ),
]

# Total recorded species richness
species_richness <- table(species_unique$Hillside)

print(species_richness)

# Recorded species richness by taxonomic group
richness_by_group <- table(
  species_unique$Taxonomic_group,
  species_unique$Hillside
)

print(richness_by_group)







# Create a summary for each hillside
sites <- c("North Hill", "South Hill")

nbn_summary <- do.call(
  rbind,
  lapply(sites, function(site) {
    
    d <- nbn_clean[nbn_clean$Hillside == site, ]
    sp <- species_unique[species_unique$Hillside == site, ]
    
    data.frame(
      Hillside = site,
      Occurrence_records = nrow(d),
      Unique_taxa = length(unique(d$`Species ID (TVK)`)),
      Recorded_species = nrow(sp),
      Earliest_year = min(d$Record_year, na.rm = TRUE),
      Latest_year = max(d$Record_year, na.rm = TRUE),
      Data_sources = length(unique(d$`Dataset ID`)),
      Precise_records_percent = round(
        mean(d$Uncertainty_m <= 100, na.rm = TRUE) * 100,
        1
      )
    )
  })
)

print(nbn_summary)

# Export descriptive results
write.csv(
  nbn_summary,
  file.path(output_dir, "NBN_historical_summary.csv"),
  row.names = FALSE
)

write.csv(
  richness_by_group,
  file.path(output_dir, "NBN_species_richness_by_group.csv")
)

write.csv(
  precision_percent,
  file.path(output_dir, "NBN_spatial_precision.csv")
)

# Check where output files have been saved
getwd()
