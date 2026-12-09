# Bog and stream invertebrate summaries, EPT records and sampling effort.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
output_dir <- "outputs/freshwater"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)

# Input: Excel Bog (3).xlsx (repository-relative path)
bog_file <- "data/raw/freshwater/Excel Bog (3).xlsx"

bog_events_raw <- read_excel(
  bog_file,
  sheet = "Sampling Events"
)

bog_occ_raw <- read_excel(
  bog_file,
  sheet = "Associated Occurrences"
)

# Retain freshwater sampling events only
aquatic_events <- bog_events_raw %>%
  filter(
    str_detect(eventID, "-INV-")
  ) %>%
  transmute(
    eventID = str_squish(eventID),
    
    Hillside = case_when(
      str_starts(eventID, "NS-") ~ "North Hill",
      str_starts(eventID, "SS-") ~ "South Hill"
    ),
    
    Habitat = case_when(
      str_detect(eventID, "-PD-") ~ "Bog",
      str_detect(eventID, "-KS-") ~ "Stream"
    ),
    
    Method = str_squish(samplingProtocol),
    Location = locationID
  )

print(aquatic_events)

# Clean freshwater occurrence records
aquatic_occ <- bog_occ_raw %>%
  mutate(
    eventID = na_if(
      str_squish(eventID),
      ""
    )
  ) %>%
  fill(eventID, .direction = "down") %>%
  filter(
    str_detect(eventID, "-INV-"),
    !is.na(occurrenceID)
  ) %>%
  transmute(
    eventID,
    occurrenceID,
    
    Scientific_name =
      str_squish(scientificName),
    
    Common_name =
      str_squish(commonName),
    
    Taxon_rank =
      str_to_lower(taxonRank),
    
    Individuals =
      as.numeric(individualCount),
    
    Status =
      str_to_lower(occurrenceStatus)
  )

# Check unmatched events
aquatic_unmatched <- aquatic_occ %>%
  anti_join(
    aquatic_events,
    by = "eventID"
  )

print(aquatic_unmatched)

# Join occurrence and event information
aquatic_data <- aquatic_occ %>%
  left_join(
    aquatic_events,
    by = "eventID"
  )

print(aquatic_data)



















# Retain positive biological records
aquatic_positive <- aquatic_data %>%
  filter(
    Status == "present",
    Individuals > 0,
    !is.na(Scientific_name)
  )

# Summarise positive detections per event
aquatic_event_counts <- aquatic_positive %>%
  group_by(eventID) %>%
  summarise(
    Total_individuals = sum(Individuals),
    
    Recorded_taxa =
      n_distinct(Scientific_name),
    
    .groups = "drop"
  )

# Retain all sampling events, including
# the South Hill stream non-detection
aquatic_event_summary <- aquatic_events %>%
  left_join(
    aquatic_event_counts,
    by = "eventID"
  ) %>%
  mutate(
    Total_individuals =
      replace_na(Total_individuals, 0),
    
    Recorded_taxa =
      replace_na(Recorded_taxa, 0)
  )

print(aquatic_event_summary, n = Inf)













aquatic_effort <- aquatic_event_summary %>%
  group_by(Hillside, Habitat) %>%
  summarise(
    Sampling_points = n(),
    
    Positive_points =
      sum(Total_individuals > 0),
    
    Total_individuals =
      sum(Total_individuals),
    
    Mean_individuals_per_point =
      mean(Total_individuals),
    
    .groups = "drop"
  )

aquatic_richness <- aquatic_positive %>%
  group_by(Hillside, Habitat) %>%
  summarise(
    Recorded_taxa =
      n_distinct(Scientific_name),
    
    Identified_species = n_distinct(
      Scientific_name[Taxon_rank == "species"]
    ),
    
    .groups = "drop"
  )

aquatic_summary <- aquatic_effort %>%
  left_join(
    aquatic_richness,
    by = c("Hillside", "Habitat")
  ) %>%
  mutate(
    Recorded_taxa =
      replace_na(Recorded_taxa, 0),
    
    Identified_species =
      replace_na(Identified_species, 0),
    
    Mean_individuals_per_point =
      round(Mean_individuals_per_point, 2)
  )

print(aquatic_summary)

















aquatic_positive <- aquatic_positive %>%
  mutate(
    Broad_group = case_when(
      
      Scientific_name == "Anisoptera" ~
        "Dragonflies",
      
      Scientific_name == "Zygoptera" ~
        "Damselflies",
      
      Scientific_name %in% c(
        "Emphermera",
        "Ephemera",
        "Ephemeroptera"
      ) ~ "Mayflies",
      
      Scientific_name %in% c(
        "Coleoptera",
        "Dytiscidae",
        "Dytiscus marginalis"
      ) ~ "Beetles",
      
      Scientific_name == "Diptera" ~
        "Flies",
      
      TRUE ~ "Other or unresolved"
    )
  )

# Retain information on original identifications
aquatic_taxa <- aquatic_positive %>%
  group_by(
    Hillside,
    Habitat,
    Scientific_name,
    Broad_group
  ) %>%
  summarise(
    Individuals = sum(Individuals),
    
    Detection_points = n_distinct(eventID),
    
    .groups = "drop"
  )

print(aquatic_taxa)

# Summarise broad groups
aquatic_group_summary <- aquatic_positive %>%
  group_by(
    Hillside,
    Habitat,
    Broad_group
  ) %>%
  summarise(
    Individuals = sum(Individuals),
    
    Detection_points = n_distinct(eventID),
    
    .groups = "drop"
  )

print(aquatic_group_summary)















# Classify EPT groups
aquatic_ept_records <- aquatic_positive %>%
  mutate(
    EPT_group = case_when(
      
      Broad_group == "Mayflies" ~
        "Ephemeroptera",
      
      Scientific_name == "Plecoptera" ~
        "Plecoptera",
      
      Scientific_name == "Trichoptera" ~
        "Trichoptera",
      
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(EPT_group))

# Summarise EPT detections
aquatic_ept_summary <- aquatic_ept_records %>%
  group_by(
    Hillside,
    Habitat,
    EPT_group
  ) %>%
  summarise(
    Individuals = sum(Individuals),
    
    Detection_points = n_distinct(eventID),
    
    .groups = "drop"
  )

print(aquatic_ept_summary)

















dir.create(
  "outputs/freshwater",
  showWarnings = FALSE
)

write.csv(
  aquatic_summary,
  "outputs/freshwater/Freshwater_summary.csv",
  row.names = FALSE
)

write.csv(
  aquatic_event_summary,
  "outputs/freshwater/Freshwater_event_summary.csv",
  row.names = FALSE
)

write.csv(
  aquatic_taxa,
  "outputs/freshwater/Freshwater_taxa.csv",
  row.names = FALSE
)

write.csv(
  aquatic_group_summary,
  "outputs/freshwater/Freshwater_group_summary.csv",
  row.names = FALSE
)

write.csv(
  aquatic_ept_summary,
  "outputs/freshwater/Freshwater_EPT_summary.csv",
  row.names = FALSE
)










aquatic_summary <- aquatic_summary %>%
  mutate(
    Mean_individuals_per_point = round(
      Total_individuals / Sampling_points,
      2
    )
  )

print(aquatic_summary)

write.csv(
  aquatic_summary,
  "outputs/freshwater/Freshwater_summary.csv",
  row.names = FALSE
)