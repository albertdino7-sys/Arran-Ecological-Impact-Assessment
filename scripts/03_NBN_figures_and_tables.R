# Desk-based figures and tables from scripts 01–02 and QGIS exports.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
# Required packages
packages <- c("dplyr", "tidyr", "ggplot2", "gt")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)

# Input: NBN_historical_summary.csv (repository-relative path)
data_dir <- "outputs/desk_based"

output_dir <- data_dir
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Function to import CSV files
read_data <- function(filename) {
  read.csv(
    file.path(if (filename %in% c("Protected_area_overlap.csv", "Nearest_SSSI.csv",
                               "Nearest_SPA.csv", "Nearest_SAC.csv")) "spatial" else data_dir, filename),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Consistent colours for both hillsides
hill_colours <- c(
  "North Hill" = "#4477AA",
  "South Hill" = "#CC6677"
)




# Import historical species richness
richness <- read_data("NBN_species_richness_by_group.csv")

# Rename the first column
names(richness)[1] <- "Taxonomic_group"

# Convert to long format for plotting
richness_long <- richness %>%
  pivot_longer(
    cols = c("North Hill", "South Hill"),
    names_to = "Hillside",
    values_to = "Recorded_species"
  ) %>%
  mutate(
    Hillside = factor(
      Hillside,
      levels = c("North Hill", "South Hill")
    ),
    Taxonomic_group = factor(
      Taxonomic_group,
      levels = rev(c(
        "Plants",
        "Fungi (including lichens)",
        "Birds",
        "Insects",
        "Mammals",
        "Fish",
        "Amphibians",
        "Other animals"
      ))
    )
  )

# Create the plot
p_richness <- ggplot(
  richness_long,
  aes(
    x = Taxonomic_group,
    y = Recorded_species,
    fill = Hillside
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = ifelse(
      Recorded_species == 0, "", Recorded_species
    )),
    position = position_dodge(width = 0.8),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  scale_fill_manual(values = hill_colours) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Number of recorded species",
    fill = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "top",
    axis.text = element_text(colour = "black")
  )

# Display the figure
print(p_richness)

# Save high-resolution figure
ggsave(
  filename = file.path(
    output_dir,
    "Figure_NBN_species_richness.png"
  ),
  plot = p_richness,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)










# Import QGIS overlap results
overlap <- read_data("Protected_area_overlap.csv")

# Import nearest designated site results
sssi <- read_data("Nearest_SSSI.csv")
spa <- read_data("Nearest_SPA.csv")
sac <- read_data("Nearest_SAC.csv")

# Function to extract the information for each designation
extract_designation <- function(nearest, designation) {
  
  area_col <- paste0(
    designation, "_SCOTLAND_fixed_area"
  )
  percent_col <- paste0(
    designation, "_SCOTLAND_fixed_pc"
  )
  
  nearest %>%
    select(Name, NAME_2, distance) %>%
    left_join(
      overlap %>%
        select(
          Name,
          all_of(area_col),
          all_of(percent_col)
        ),
      by = "Name"
    ) %>%
    transmute(
      Designation = designation,
      Designated_site = NAME_2,
      Hillside = ifelse(
        Name == "northern plot",
        "North Hill",
        "South Hill"
      ),
      Overlap_ha = round(.data[[area_col]] / 10000, 2),
      Overlap_percent = round(.data[[percent_col]], 2),
      Distance_km = round(distance / 1000, 3)
    )
}

# Combine all three designations
designated_table <- bind_rows(
  extract_designation(sssi, "SSSI"),
  extract_designation(spa, "SPA"),
  extract_designation(sac, "SAC")
) %>%
  arrange(
    match(Designation, c("SSSI", "SPA", "SAC")),
    Hillside
  )

View(designated_table)

# Save numerical results
write.csv(
  designated_table,
  file.path(output_dir, "Table_designated_sites.csv"),
  row.names = FALSE
)

# Format the report table
gt_designated <- designated_table %>%
  gt() %>%
  cols_label(
    Designation = "Designation",
    Designated_site = "Designated site",
    Hillside = "Candidate site",
    Overlap_ha = "Overlap (ha)",
    Overlap_percent = "Overlap (%)",
    Distance_km = "Distance (km)"
  ) %>%
  fmt_number(
    columns = c(Overlap_ha, Overlap_percent),
    decimals = 2
  ) %>%
  fmt_number(
    columns = Distance_km,
    decimals = 3
  ) %>%
  tab_source_note(
    source_note = paste(
      "Source: NatureScot designated site boundaries;",
      "spatial analysis conducted in QGIS."
    )
  )

gt_designated

gtsave(
  gt_designated,
  filename = "Table_designated_sites.html",
  path = output_dir
)














# Import corrected SBL and JNCC results
sbl_results <- read_data("NBN_SBL_matches_2.csv")
jncc_results <- read_data("NBN_JNCC_matches.csv")

# Input: representative species for the main report (repository-relative path)
selected_species <- c(
  "Sciurus vulgaris",
  "Sorbus arranensis",
  "Saxicola rubetra",
  "Sympetrum danae",
  "Aeshna juncea",
  "Anguilla anguilla",
  "Succisa pratensis",
  "Boloria selene",
  "Bufo bufo"
)

# Extract SBL conservation information
sbl_status <- sbl_results %>%
  filter(Scientific_name %in% selected_species) %>%
  transmute(
    Scientific_name,
    Status = ifelse(
      Entry_type == "Assemblage member",
      paste0("SBL: ", SBL_entry, " member"),
      "SBL"
    )
  ) %>%
  distinct()

# Extract relevant JNCC conservation information
jncc_status <- jncc_results %>%
  filter(
    Scientific_name %in% selected_species,
    Conservation_group %in% c(
      "Regional IUCN Red List",
      "Birds of Conservation Concern"
    )
  ) %>%
  transmute(
    Scientific_name,
    Status = case_when(
      Conservation_group == "Regional IUCN Red List" ~
        paste0("Regional IUCN: ", Designation),
      
      Conservation_group == "Birds of Conservation Concern" ~
        paste0(
          "BoCC5: ",
          sub("Bird Population Status - ", "", Designation)
        )
    )
  ) %>%
  distinct()

# Combine conservation information
status_summary <- bind_rows(sbl_status, jncc_status) %>%
  distinct() %>%
  group_by(Scientific_name) %>%
  summarise(
    Conservation_status = paste(Status, collapse = "; "),
    .groups = "drop"
  )

# Extract historical evidence for each hillside
species_evidence <- bind_rows(
  sbl_results %>%
    select(
      Hillside,
      Scientific_name,
      Common_name,
      Records,
      Latest_year,
      Best_precision_m
    ),
  jncc_results %>%
    select(
      Hillside,
      Scientific_name,
      Common_name,
      Records,
      Latest_year,
      Best_precision_m
    )
) %>%
  filter(Scientific_name %in% selected_species) %>%
  distinct(Hillside, Scientific_name, .keep_all = TRUE) %>%
  mutate(
    Evidence = paste0(
      Records, "; ",
      Latest_year, "; ",
      Best_precision_m, " m"
    )
  ) %>%
  select(
    Scientific_name,
    Common_name,
    Hillside,
    Evidence
  ) %>%
  pivot_wider(
    names_from = Hillside,
    values_from = Evidence,
    values_fill = "Not recorded"
  )

# Combine conservation status and historical evidence
species_table <- species_evidence %>%
  left_join(
    status_summary,
    by = "Scientific_name"
  ) %>%
  select(
    Common_name,
    Scientific_name,
    Conservation_status,
    `North Hill`,
    `South Hill`
  ) %>%
  arrange(match(Scientific_name, selected_species))

View(species_table)

# Save CSV
write.csv(
  species_table,
  file.path(output_dir, "Table_conservation_species.csv"),
  row.names = FALSE
)

# Format the report table
gt_species <- species_table %>%
  gt() %>%
  cols_label(
    Common_name = "Common name",
    Scientific_name = "Scientific name",
    Conservation_status = "Conservation designation"
  ) %>%
  tab_style(
    style = cell_text(style = "italic"),
    locations = cells_body(columns = Scientific_name)
  ) %>%
  tab_source_note(
    source_note = paste(
      "Hillside entries show number of historical records;",
      "latest recording year; minimum coordinate uncertainty."
    )
  ) %>%
  tab_source_note(
    source_note = paste(
      "SBL: revised Scottish Biodiversity List;",
      "BoCC5: Birds of Conservation Concern 5."
    )
  ) %>%
  tab_source_note(
    source_note = paste(
      "Not recorded indicates no matching historical record",
      "in this screening dataset, not confirmed absence."
    )
  )

gt_species

gtsave(
  gt_species,
  filename = "Table_conservation_species.html",
  path = output_dir
)














# Import the historical summary
historical <- read_data("NBN_historical_summary.csv")

# Prepare the summary table
historical_table <- historical %>%
  transmute(
    Hillside,
    `Occurrence records` = Occurrence_records,
    `Recorded taxa (all ranks)` = Unique_taxa,
    `Recorded species` = Recorded_species,
    `Recording period` = paste0(
      Earliest_year, "-", Latest_year
    ),
    `Number of contributing datasets` = Data_sources,
    `Records with uncertainty of 100 m or less (%)` =
      Precise_records_percent
  ) %>%
  mutate(across(everything(), as.character)) %>%
  pivot_longer(
    cols = -Hillside,
    names_to = "Measure",
    values_to = "Value"
  ) %>%
  pivot_wider(
    names_from = Hillside,
    values_from = Value
  )

View(historical_table)

# Save CSV
write.csv(
  historical_table,
  file.path(output_dir, "Table_NBN_historical_summary.csv"),
  row.names = FALSE
)

# Format table
gt_historical <- historical_table %>%
  gt() %>%
  cols_label(
    Measure = "Historical data characteristic"
  ) %>%
  cols_align(
    align = "center",
    columns = c("North Hill", "South Hill")
  ) %>%
  tab_source_note(
    source_note = paste(
      "Source: filtered NBN Atlas occurrence records.",
      "Species richness includes species-level",
      "identifications only."
    )
  )

gt_historical

gtsave(
  gt_historical,
  filename = "Table_NBN_historical_summary.html",
  path = output_dir
)