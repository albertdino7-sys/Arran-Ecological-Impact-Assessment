# Camera-trap detections and effort summaries.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
output_dir <- "outputs/mammals"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)

# Input: the latest mammal workbook (repository-relative path)
mam_file <- "data/raw/mammals/event_ipt_MamGroup 2.xlsx"

# Check workbook sheets
excel_sheets(mam_file)

# Import sampling events and occurrences
mam_events_raw <- read_excel(
  mam_file,
  sheet = "Sampling Events"
)

mam_occ_raw <- read_excel(
  mam_file,
  sheet = "Associated Occurences"
)

# Clean sampling-event data
mam_events <- mam_events_raw %>%
  transmute(
    eventID = str_trim(eventID),
    Hillside = `locationID (which hill)`,
    CameraID = CameraID,
    Date = eventDate,
    Timing = Timing,
    Effort_raw = `Sampling Effort`,
    LocationNotes = LocationNotes,
    
    # Convert recorded effort into camera-days
    Camera_days = case_when(
      str_detect(Effort_raw, "1/2") ~ 1/2,
      str_detect(Effort_raw, "1/3") ~ 1/3,
      str_detect(Effort_raw, "^1 camera") ~ 1,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(eventID))

# Clean photographic occurrence data
mam_occ <- mam_occ_raw %>%
  transmute(
    eventID = str_trim(eventID),
    occurrenceID = occurrenceID,
    Common_name = str_squish(`Common Name`),
    Scientific_name = str_squish(ScientificName),
    Individuals_in_image = as.numeric(QuantityIndividuals),
    Habitat = HabitatType,
    ImageID = ImageID
  ) %>%
  filter(
    !is.na(eventID),
    !is.na(Scientific_name)
  )

# Identify occurrence records without corresponding events
unmatched_mammal_records <- mam_occ %>%
  anti_join(mam_events, by = "eventID")

print(unmatched_mammal_records)

# Join occurrences to sampling-event metadata
mam_data <- mam_occ %>%
  left_join(mam_events, by = "eventID") %>%
  mutate(
    Domestic = Scientific_name == "Felis catus"
  )

print(mam_data)












mam_effort <- mam_events %>%
  group_by(Hillside) %>%
  summarise(
    Cameras = n_distinct(CameraID),
    Sampling_events = n_distinct(eventID),
    Camera_days = sum(Camera_days),
    .groups = "drop"
  )

print(mam_effort)

# Number of events containing mammal records
mam_positive_events <- mam_data %>%
  group_by(Hillside) %>%
  summarise(
    Positive_events = n_distinct(eventID),
    .groups = "drop"
  )

# Combine effort and positive detections
mam_effort <- mam_effort %>%
  left_join(
    mam_positive_events,
    by = "Hillside"
  ) %>%
  mutate(
    Positive_events = replace_na(
      Positive_events, 0
    ),
    Events_without_records =
      Sampling_events - Positive_events,
    Camera_days = round(Camera_days, 2)
  )

print(mam_effort)
















mam_richness <- mam_data %>%
  group_by(Hillside) %>%
  summarise(
    Total_species = n_distinct(Scientific_name),
    
    Wild_mammal_species = n_distinct(
      Scientific_name[!Domestic]
    ),
    
    Domestic_species = n_distinct(
      Scientific_name[Domestic]
    ),
    
    Photographic_records = n(),
    
    .groups = "drop"
  )

print(mam_richness)













mam_species_summary <- mam_data %>%
  group_by(
    Hillside,
    Common_name,
    Scientific_name
  ) %>%
  summarise(
    Detection_events = n_distinct(eventID),
    
    Photographic_records = n(),
    
    Maximum_individuals_in_image =
      max(Individuals_in_image, na.rm = TRUE),
    
    Habitats = paste(
      sort(unique(Habitat)),
      collapse = "; "
    ),
    
    .groups = "drop"
  ) %>%
  left_join(
    mam_effort %>%
      select(Hillside, Sampling_events),
    by = "Hillside"
  ) %>%
  mutate(
    Recording_frequency = round(
      100 * Detection_events / Sampling_events,
      1
    )
  )

print(mam_species_summary)













mam_comparison <- mam_data %>%
  distinct(
    Hillside,
    eventID,
    Common_name,
    Scientific_name
  ) %>%
  count(
    Common_name,
    Scientific_name,
    Hillside,
    name = "Detection_events"
  ) %>%
  pivot_wider(
    names_from = Hillside,
    values_from = Detection_events,
    values_fill = 0
  ) %>%
  arrange(Scientific_name)

print(mam_comparison)














library(gt)

mam_table <- mam_comparison %>%
  gt() %>%
  cols_label(
    Common_name = "Common name",
    Scientific_name = "Scientific name",
    `North Hill` = "North Hill (events)",
    `South Hill` = "South Hill (events)"
  ) %>%
  tab_style(
    style = cell_text(style = "italic"),
    locations = cells_body(
      columns = Scientific_name
    )
  ) %>%
  tab_source_note(
    source_note = paste(
      "North Hill: 6 sampling events.",
      "South Hill: 3 sampling events.",
      "Values represent events containing",
      "recorded species detections."
    )
  )

mam_table

gtsave(
  mam_table,
  "outputs/mammals/Table_mammal_detections.html"
)














dir.create(
  "outputs/mammals",
  showWarnings = FALSE
)

write.csv(
  mam_effort,
  "outputs/mammals/Mammal_sampling_summary.csv",
  row.names = FALSE
)

write.csv(
  mam_richness,
  "outputs/mammals/Mammal_richness_summary.csv",
  row.names = FALSE
)

write.csv(
  mam_species_summary,
  "outputs/mammals/Mammal_species_summary.csv",
  row.names = FALSE
)

write.csv(
  mam_comparison,
  "outputs/mammals/Table_mammal_detections.csv",
  row.names = FALSE
)