# Point counts, passive acoustic birds/bats, conservation screening and plots.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
output_dir <- "outputs/birds_bats"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)


# ============================================================
# 05_Bird_and_bat_analysis.R
# Descriptive analysis of bird and bat surveys
# ============================================================

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(readr)

# Input: the latest bird and bat Excel workbook (repository-relative path)
bird_file <- "data/raw/birds_bats/event_ipt_template_v2_example_data (3).xlsx"

events_raw <- read_excel(
  bird_file,
  sheet = "Sampling Events",
  col_types = "text"
)

occurrences_raw <- read_excel(
  bird_file,
  sheet = "Associated Occurrences",
  col_types = "text"
)

dir.create("outputs/birds_bats", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# Clean sampling event metadata
# ------------------------------------------------------------

events <- events_raw %>%
  mutate(eventID = str_trim(eventID)) %>%
  filter(str_detect(eventID, "^(NS|SS)-BBS-(PC|AUBI|AUBA)-")) %>%
  mutate(
    Hill = if_else(str_starts(eventID, "NS"),
                   "North Hill", "South Hill"),
    Method = case_when(
      str_detect(eventID, "-PC-") ~ "Point count",
      str_detect(eventID, "-AUBI-") ~ "Acoustic birds",
      str_detect(eventID, "-AUBA-") ~ "Acoustic bats"
    )
  )

# Clean misspellings and synonymous scientific names

correct_names <- function(x) {
  
  x <- str_squish(x)
  
  # Remove unidentified and missing-value placeholders
  x[x %in% c("", "NA", "N/A", "NULL")] <- NA_character_
  
  recode(
    x,
    "Fringillia coelebs" = "Fringilla coelebs",
    "Fingillia coelebs" = "Fringilla coelebs",
    "Fingilla coelebs" = "Fringilla coelebs",
    "Certhia familaris" = "Certhia familiaris",
    "Corvus monedula" = "Coloeus monedula",
    "Corvus modedula" = "Coloeus monedula",
    "Tachybatus ruficollis" = "Tachybaptus ruficollis",
    "Turdus illiacus" = "Turdus iliacus",
    "Phyloscopus inornatus" = "Phylloscopus inornatus",
    "Plectous auritus" = "Plecotus auritus",
    "Plectos auritus" = "Plecotus auritus",
    "Plectous austriacus" = "Plecotus austriacus",
    "Pleoctus austriacus" = "Plecotus austriacus",
    "Pipistellus pipistrellus" = "Pipistrellus pipistrellus",
    "Myotis natterei" = "Myotis nattereri",
    "Corvus corone/corvus cornix" =
      "Corvus corone / Corvus cornix",
    
    # Additional corrections identified during validation
    "Streptopeliadecaocto" = "Streptopelia decaocto",
    "Aquila chrisaetos" = "Aquila chrysaetos"
  )
}


# Clean occurrence records
occurrences <- occurrences_raw %>%
  mutate(eventID = str_trim(eventID)) %>%
  filter(str_detect(eventID, "^(NS|SS)-BBS-(PC|AUBI|AUBA)-")) %>%
  mutate(
    Original_name = scientificName,
    Species = correct_names(scientificName),
    Hill = if_else(str_starts(eventID, "NS"),
                   "North Hill", "South Hill"),
    Method = case_when(
      str_detect(eventID, "-PC-") ~ "Point count",
      str_detect(eventID, "-AUBI-") ~ "Acoustic birds",
      str_detect(eventID, "-AUBA-") ~ "Acoustic bats"
    ),
    Count = suppressWarnings(as.numeric(individualCount)),
    Status = suppressWarnings(as.numeric(occurrenceStatus)),
    Identified_species = !is.na(Species) &
      Species != "" &
      !str_detect(Species, "/")
  )

# Identify genuinely positive, named detections
positive_records <- occurrences %>%
  filter(
    Status == 1,
    !is.na(Species),
    Species != ""
  )

# Identify duplicate observations within events
duplicate_records <- positive_records %>%
  count(Hill, Method, eventID, Species) %>%
  filter(n > 1)

# Identify records with missing event metadata
unmatched_records <- occurrences %>%
  anti_join(events, by = "eventID")

write_csv(
  duplicate_records,
  "outputs/birds_bats/Duplicate_records_check.csv"
)

write_csv(
  unmatched_records,
  "outputs/birds_bats/Unmatched_event_records.csv"
)

# Sampling-effort summary
survey_effort <- events %>%
  group_by(Hill, Method) %>%
  summarise(
    Events = n_distinct(eventID),
    Locations = n_distinct(locality, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  survey_effort,
  "outputs/birds_bats/Survey_effort.csv"
)

print(survey_effort)













# ============================================================
# Bird point-count analysis
# ============================================================

point_events <- events %>%
  filter(Method == "Point count")

point_effort <- point_events %>%
  count(Hill, name = "Survey_events")

point_records <- positive_records %>%
  filter(Method == "Point count") %>%
  group_by(Hill, eventID, Species, Identified_species) %>%
  summarise(
    Recorded_count = if (all(is.na(Count))) {
      NA_real_
    } else {
      max(Count, na.rm = TRUE)
    },
    .groups = "drop"
  )

# Richness for each individual survey event
point_event_richness <- point_records %>%
  group_by(Hill, eventID) %>%
  summarise(
    Recorded_taxa = n_distinct(Species),
    Species_richness = n_distinct(
      Species[Identified_species]
    ),
    Recorded_individuals = sum(
      Recorded_count, na.rm = TRUE
    ),
    .groups = "drop"
  )

# Overall summary for each hillside
point_summary <- point_records %>%
  group_by(Hill) %>%
  summarise(
    Recorded_taxa = n_distinct(Species),
    Species_richness = n_distinct(
      Species[Identified_species]
    ),
    Total_recorded_individuals = sum(
      Recorded_count, na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  left_join(
    point_event_richness %>%
      group_by(Hill) %>%
      summarise(
        Mean_species_per_event = round(
          mean(Species_richness), 2
        ),
        .groups = "drop"
      ),
    by = "Hill"
  ) %>%
  left_join(point_effort, by = "Hill")

# Taxon detection frequency on each hillside
point_frequency <- point_records %>%
  group_by(Hill, Species) %>%
  summarise(
    Detection_events = n_distinct(eventID),
    Recorded_individuals = sum(
      Recorded_count, na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  complete(
    Species,
    Hill = c("North Hill", "South Hill"),
    fill = list(
      Detection_events = 0,
      Recorded_individuals = 0
    )
  ) %>%
  left_join(point_effort, by = "Hill") %>%
  mutate(
    Frequency_percent = round(
      100 * Detection_events / Survey_events, 1
    )
  )

write_csv(
  point_summary,
  "outputs/birds_bats/Point_count_summary.csv"
)

write_csv(
  point_event_richness,
  "outputs/birds_bats/Point_count_event_richness.csv"
)

write_csv(
  point_frequency,
  "outputs/birds_bats/Point_count_species_frequency.csv"
)

print(point_summary)

















# ============================================================
# Passive acoustic bird monitoring
# ============================================================

acoustic_events <- events %>%
  filter(Method == "Acoustic birds")

acoustic_effort <- acoustic_events %>%
  count(Hill, name = "Survey_events")

acoustic_records <- positive_records %>%
  filter(Method == "Acoustic birds") %>%
  distinct(Hill, eventID, Species, Identified_species)

# Summarise events containing named detections
acoustic_event_check <- acoustic_events %>%
  select(Hill, eventID, locality) %>%
  left_join(
    acoustic_records %>%
      count(eventID, name = "Named_detections"),
    by = "eventID"
  ) %>%
  mutate(
    Named_detections = replace_na(Named_detections, 0),
    Event_status = if_else(
      Named_detections > 0,
      "Named detections recorded",
      "No named detection recorded"
    )
  )

# Overall acoustic bird summary
acoustic_summary <- acoustic_records %>%
  group_by(Hill) %>%
  summarise(
    Recorded_taxa = n_distinct(Species),
    Species_richness = n_distinct(
      Species[Identified_species]
    ),
    Events_with_named_detections = n_distinct(eventID),
    Species_event_detections = n(),
    .groups = "drop"
  ) %>%
  left_join(acoustic_effort, by = "Hill") %>%
  mutate(
    Events_without_named_detections =
      Survey_events - Events_with_named_detections
  )

# Taxon detection frequencies
acoustic_frequency <- acoustic_records %>%
  group_by(Hill, Species) %>%
  summarise(
    Detection_events = n_distinct(eventID),
    .groups = "drop"
  ) %>%
  complete(
    Species,
    Hill = c("North Hill", "South Hill"),
    fill = list(Detection_events = 0)
  ) %>%
  left_join(acoustic_effort, by = "Hill") %>%
  mutate(
    Frequency_percent = round(
      100 * Detection_events / Survey_events, 1
    )
  )

write_csv(
  acoustic_summary,
  "outputs/birds_bats/Acoustic_bird_summary.csv"
)

write_csv(
  acoustic_frequency,
  "outputs/birds_bats/Acoustic_bird_species_frequency.csv"
)

write_csv(
  acoustic_event_check,
  "outputs/birds_bats/Acoustic_bird_event_check.csv"
)

print(acoustic_summary)


















# ============================================================
# Comparison of bird survey methods
# ============================================================

combined_birds <- bind_rows(
  point_records %>%
    filter(Identified_species) %>%
    distinct(Hill, Species) %>%
    mutate(Method = "Point_count"),
  
  acoustic_records %>%
    filter(Identified_species) %>%
    distinct(Hill, Species) %>%
    mutate(Method = "Acoustic")
)

bird_method_comparison <- combined_birds %>%
  mutate(Present = 1L) %>%
  distinct(Hill, Species, Method, Present) %>%
  pivot_wider(
    names_from = Method,
    values_from = Present,
    values_fill = 0
  ) %>%
  mutate(
    Detection_method = case_when(
      Point_count == 1 & Acoustic == 1 ~ "Both methods",
      Point_count == 1 ~ "Point count only",
      Acoustic == 1 ~ "Acoustic only"
    )
  )

combined_bird_summary <- bird_method_comparison %>%
  group_by(Hill) %>%
  summarise(
    Combined_species_richness = n_distinct(Species),
    Both_methods = sum(Detection_method == "Both methods"),
    Point_count_only = sum(
      Detection_method == "Point count only"
    ),
    Acoustic_only = sum(
      Detection_method == "Acoustic only"
    ),
    .groups = "drop"
  )

bird_site_comparison <- bird_method_comparison %>%
  distinct(Hill, Species) %>%
  mutate(Present = 1L) %>%
  pivot_wider(
    names_from = Hill,
    values_from = Present,
    values_fill = 0
  )

write_csv(
  bird_method_comparison,
  "outputs/birds_bats/Bird_species_by_method.csv"
)

write_csv(
  combined_bird_summary,
  "outputs/birds_bats/Combined_bird_summary.csv"
)

write_csv(
  bird_site_comparison,
  "outputs/birds_bats/Bird_species_site_comparison.csv"
)

print(combined_bird_summary)






















# ============================================================
# Passive acoustic bat monitoring
# ============================================================

bat_events <- events %>%
  filter(Method == "Acoustic bats")

bat_records <- positive_records %>%
  filter(Method == "Acoustic bats") %>%
  distinct(Hill, eventID, Species)

# Number of events represented in the occurrence dataset
bat_occurrence_effort <- occurrences %>%
  filter(Method == "Acoustic bats") %>%
  group_by(Hill) %>%
  summarise(
    Events_in_occurrence_data = n_distinct(eventID),
    .groups = "drop"
  )

# Provisional richness and positive event-level detections
bat_summary <- bat_records %>%
  group_by(Hill) %>%
  summarise(
    Provisional_species_richness = n_distinct(Species),
    Events_with_positive_detections = n_distinct(eventID),
    Species_event_detections = n(),
    .groups = "drop"
  ) %>%
  left_join(
    bat_events %>%
      count(Hill, name = "Events_in_metadata"),
    by = "Hill"
  ) %>%
  left_join(bat_occurrence_effort, by = "Hill")

# Detection events for each provisionally identified species
bat_frequency <- bat_records %>%
  group_by(Hill, Species) %>%
  summarise(
    Positive_detection_events = n_distinct(eventID),
    .groups = "drop"
  ) %>%
  complete(
    Species,
    Hill = c("North Hill", "South Hill"),
    fill = list(Positive_detection_events = 0)
  )

# Potential report table
bat_table <- bat_frequency %>%
  pivot_wider(
    names_from = Hill,
    values_from = Positive_detection_events
  ) %>%
  arrange(Species)

write_csv(
  bat_summary,
  "outputs/birds_bats/Bat_summary.csv"
)

write_csv(
  bat_frequency,
  "outputs/birds_bats/Bat_detection_frequency.csv"
)

write_csv(
  bat_table,
  "outputs/birds_bats/Table_bat_detections.csv"
)

print(bat_summary)
print(bat_table)



















# ============================================================
# Conservation status screening
# ============================================================

# Input: the JNCC taxon-designations-20260609.xlsx file (repository-relative path)
jncc_file <- "data/raw/desk_based/taxon-designations-20260609.xlsx"

jncc <- read_excel(
  jncc_file,
  sheet = "Master List",
  skip = 1
)

# Input: the revised Scottish Biodiversity List Excel file (repository-relative path)
sbl_file <- "data/raw/desk_based/Scottish2BList2Brevised2B2529.xlsx"

sbl <- read_excel(
  sbl_file,
  sheet = "SBL - Species",
  skip = 2
)

# All identified bird species
bird_species_list <- combined_birds %>%
  distinct(Hill, Species, Method)

# Birds of Conservation Concern screening
bocc <- jncc %>%
  filter(
    `Designation abbreviation` %in%
      c("Bird-Red", "Bird-Amber")
  ) %>%
  transmute(
    Species = correct_names(`Recommended taxon name`),
    Common_name = `Common name`,
    BoCC_status = `Designation`
  ) %>%
  distinct(Species, BoCC_status, .keep_all = TRUE)

bocc_matches <- bird_species_list %>%
  inner_join(bocc, by = "Species")

# Revised Scottish Biodiversity List screening
sbl_species <- sbl %>%
  transmute(
    Species = correct_names(`Scientific name`),
    SBL_common_name = `Common name`
  ) %>%
  filter(!is.na(Species)) %>%
  distinct(Species, .keep_all = TRUE)

sbl_bird_matches <- bird_species_list %>%
  inner_join(sbl_species, by = "Species")

sbl_bat_matches <- bat_records %>%
  distinct(Hill, Species) %>%
  inner_join(sbl_species, by = "Species") %>%
  mutate(Identification_status = "Provisional acoustic identification")

write_csv(
  bocc_matches,
  "outputs/birds_bats/Bird_BoCC_matches.csv"
)

write_csv(
  sbl_bird_matches,
  "outputs/birds_bats/Bird_SBL_matches.csv"
)

write_csv(
  sbl_bat_matches,
  "outputs/birds_bats/Bat_SBL_matches.csv"
)




















# ============================================================
# Figures for bird survey results
# ============================================================

hill_colours <- c(
  "North Hill" = "#4477AA",
  "South Hill" = "#CC6677"
)

make_frequency_plot <- function(data, axis_label) {
  
  top_taxa <- data %>%
    group_by(Species) %>%
    summarise(
      Mean_frequency = mean(Frequency_percent),
      .groups = "drop"
    ) %>%
    arrange(desc(Mean_frequency), Species) %>%
    slice_head(n = 10)
  
  plot_data <- data %>%
    filter(Species %in% top_taxa$Species) %>%
    mutate(
      Species = factor(
        Species,
        levels = rev(top_taxa$Species)
      ),
      Hill = factor(
        Hill,
        levels = c("North Hill", "South Hill")
      )
    )
  
  ggplot(
    plot_data,
    aes(
      x = Species,
      y = Frequency_percent,
      fill = Hill
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.7
    ) +
    coord_flip() +
    scale_fill_manual(values = hill_colours) +
    scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(
      x = NULL,
      y = axis_label,
      fill = NULL
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "top",
      axis.text.y = element_text(
        face = "italic",
        colour = "black"
      ),
      axis.text.x = element_text(colour = "black"),
      axis.line = element_line(colour = "black")
    )
}

# Figure 5: point counts
figure5 <- make_frequency_plot(
  point_frequency,
  "Point-count events with recorded detection (%)"
)

print(figure5)

ggsave(
  "outputs/birds_bats/Figure_point_count_birds.png",
  plot = figure5,
  width = 9,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Figure 6: acoustic birds
figure6 <- make_frequency_plot(
  acoustic_frequency,
  "Listed acoustic events with recorded detection (%)"
)

print(figure6)

ggsave(
  "outputs/birds_bats/Figure_acoustic_birds.png",
  plot = figure6,
  width = 9,
  height = 6,
  dpi = 300,
  bg = "white"
)



















