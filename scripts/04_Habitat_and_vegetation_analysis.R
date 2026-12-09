# Phase 1 habitat recording, vegetation composition, bog vegetation, target notes and map.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
# Section 3.2: Habitat and vegetation analysis

packages <- c(
  "readxl", "dplyr", "tidyr", "stringr",
  "ggplot2", "sf", "gt", "ggspatial"
)

missing_packages <- packages[
  !packages %in% installed.packages()[, "Package"]
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(lapply(packages, library, character.only = TRUE))

# Input: event_ipt_VegGroup_v2 (new).xlsx (repository-relative path)
veg_file <- "data/raw/vegetation/event_ipt_VegGroup_v2 (new).xlsx"

# Input: Excel Bog (3).xlsx (repository-relative path)
bog_file <- "data/raw/freshwater/Excel Bog (3).xlsx"

# Input: proposed sites.kml (repository-relative path)
kml_file <- "spatial/proposed sites.kml"

# Create output folder
output_dir <- "outputs/vegetation"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

hill_colours <- c(
  "North Hill" = "#4477AA",
  "South Hill" = "#CC6677"
)

excel_sheets(veg_file)










# Identify the correct worksheets

north_sheet <- grep(
  "^Associated Occurrences - North",
  excel_sheets(veg_file),
  value = TRUE
)[1]

south_sheet <- "Associated Occurrences - South"

north_raw <- read_excel(
  veg_file,
  sheet = north_sheet,
  col_types = "text"
)

south_raw <- read_excel(
  veg_file,
  sheet = south_sheet,
  col_types = "text"
)

# Standardise column names and retain relevant fields

prepare_vegetation <- function(data, hillside, location_col) {
  
  data %>%
    transmute(
      Hillside = hillside,
      Source = "Vegetation team",
      Event_ID = eventID,
      Occurrence_ID = occurrenceID,
      Habitat_original = `Habitat type`,
      Phase1_code = `Phase 1 Habitat Code (JNCC)`,
      Common_name = `Common Name`,
      Scientific_original = scientificName,
      Rank = HighesttaxonRank,
      DAFOR = `Abundance (DAFOR)`,
      Point = .data[[location_col]],
      Latitude = suppressWarnings(
        as.numeric(decimalLatitude)
      ),
      Longitude = suppressWarnings(
        as.numeric(decimalLongitude)
      ),
      Target_note = TargetNotes
    ) %>%
    filter(!is.na(Occurrence_ID))
}

north <- prepare_vegetation(
  north_raw,
  "North Hill",
  "what3words"
)

south <- prepare_vegetation(
  south_raw,
  "South Hill",
  "What3Words"
)

veg <- bind_rows(north, south) %>%
  mutate(
    Point = str_remove_all(str_squish(Point), "/"),
    Phase1_code = str_to_upper(
      str_squish(Phase1_code)
    ),
    Habitat_text = str_to_lower(
      str_squish(Habitat_original)
    )
  )

# Check the numbers of imported records
veg %>% count(Hillside)













veg <- veg %>%
  mutate(
    Habitat_group = case_when(
      str_detect(Habitat_text, "mosaic") ~
        "Habitat mosaic",
      
      str_detect(Habitat_text, "wet modified bog") ~
        "Wet modified bog",
      
      str_detect(Habitat_text, "marsh") ~
        "Marshy grassland",
      
      str_detect(Habitat_text, "neutral grassland") ~
        "Neutral grassland (uncertain)",
      
      Habitat_text == "improved grassland" ~
        "Improved grassland",
      
      str_detect(Habitat_text, "grassland|acidic moorland") ~
        "Acid grassland",
      
      str_detect(Habitat_text, "bracken") ~
        "Bracken",
      
      str_detect(Habitat_text, "heath") ~
        "Heath",
      
      str_detect(Habitat_text, "woodland") ~
        "Woodland",
      
      str_detect(Habitat_text, "scrub") ~
        "Scrub",
      
      TRUE ~ "Unclassified"
    )
  )

# Inspect original habitat descriptions and codes
habitat_classification <- veg %>%
  distinct(
    Hillside,
    Habitat_original,
    Phase1_code,
    Habitat_group
  ) %>%
  arrange(Hillside, Habitat_group)

write.csv(
  habitat_classification,
  file.path(output_dir, "Habitat_classification_audit.csv"),
  row.names = FALSE
)

print(habitat_classification, n = Inf)


















# Identify coordinates suitable for mapping

veg <- veg %>%
  mutate(
    Valid_coordinate =
      !is.na(Latitude) &
      !is.na(Longitude) &
      between(Latitude, 55.68, 55.73) &
      between(Longitude, -5.31, -5.24)
  )

# Return a coordinate only if values are consistent
# Differences exceeding approximately 20 m in latitude
# are treated as uncertain rather than arbitrarily corrected.

safe_coordinate <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  if (max(x) - min(x) > 0.0002) {
    return(NA_real_)
  }
  
  median(x)
}

# One row per vegetation recording location

veg_points <- veg %>%
  filter(!is.na(Point), Point != "") %>%
  group_by(Hillside, Point) %>%
  summarise(
    Habitat_group = if (n_distinct(Habitat_group) == 1) {
      first(Habitat_group)
    } else {
      "Conflicting habitat labels"
    },
    
    Latitude = safe_coordinate(
      Latitude[Valid_coordinate]
    ),
    
    Longitude = safe_coordinate(
      Longitude[Valid_coordinate]
    ),
    
    Observation_rows = n(),
    
    .groups = "drop"
  ) %>%
  mutate(
    Source = "Vegetation team",
    Mappable = !is.na(Latitude) & !is.na(Longitude)
  )

veg_points %>%
  group_by(Hillside) %>%
  summarise(
    Recording_locations = n(),
    Mappable_locations = sum(Mappable),
    .groups = "drop"
  )

write.csv(
  veg_points,
  file.path(output_dir, "Veg_recording_locations.csv"),
  row.names = FALSE
)















habitat_summary <- veg_points %>%
  count(Habitat_group, Hillside, name = "Locations") %>%
  pivot_wider(
    names_from = Hillside,
    values_from = Locations,
    values_fill = 0
  ) %>%
  arrange(Habitat_group)

print(habitat_summary)

write.csv(
  habitat_summary,
  file.path(output_dir, "Table_habitat_summary.csv"),
  row.names = FALSE
)

habitat_table <- habitat_summary %>%
  gt() %>%
  cols_label(
    Habitat_group = "Broad habitat category"
  ) %>%
  tab_source_note(
    source_note = paste(
      "Values represent recorded locations,",
      "not habitat area or percentage cover."
    )
  )

gtsave(
  habitat_table,
  file.path(output_dir, "Table_habitat_summary.html")
)
















clean_taxon <- function(x) {
  
  x <- str_to_lower(str_squish(x))
  
  recode(
    x,
    
    "deschampia flexuosa" =
      "deschampsia flexuosa",
    
    "deschampia cespitosa" =
      "deschampsia cespitosa",
    
    "vaccinum myrtillus" =
      "vaccinium myrtillus",
    
    "rhododedron ponticum" =
      "rhododendron ponticum",
    
    "rhododendrum ponticum" =
      "rhododendron ponticum",
    
    "rhodendron ponticum" =
      "rhododendron ponticum",
    
    "rohododendron ponticum" =
      "rhododendron ponticum",
    
    "juncus effesus" =
      "juncus effusus",
    
    "hypochaeris radicat" =
      "hypochaeris radicata",
    
    "rubus fruticosis" =
      "rubus fruticosus agg.",
    
    "rubus fruticosa" =
      "rubus fruticosus agg.",
    
    "rubus fruticosus" =
      "rubus fruticosus agg.",
    
    "rubus spp." =
      "rubus spp.",
    
    "sphagnum" =
      "sphagnum spp.",
    
    "sphagnum flesum" =
      "sphagnum spp.",
    
    .default = x
  )
}

veg <- veg %>%
  mutate(
    Taxon = clean_taxon(Scientific_original),
    
    # Flag unresolved or conflicting identifications
    Uncertain_identification =
      
      Taxon %in% c("potentilla simplex") |
      
      (
        Taxon == "pteridium aquilinum" &
          str_detect(
            str_to_lower(Common_name),
            "hawthorn"
          )
      ),
    
    Species_level =
      str_to_lower(str_squish(Rank)) == "species" &
      !str_detect(Taxon, "spp\\\\.|agg\\\\.") &
      !Uncertain_identification
  )

# Review uncertain records

uncertain_records <- veg %>%
  filter(
    Uncertain_identification |
      is.na(Taxon)
  )

write.csv(
  uncertain_records,
  file.path(output_dir, "Veg_uncertain_identifications.csv"),
  row.names = FALSE
)

print(uncertain_records)




















veg_richness <- veg %>%
  group_by(Hillside) %>%
  summarise(
    Observation_rows = n(),
    
    Recording_locations = n_distinct(
      Point, na.rm = TRUE
    ),
    
    Recorded_taxa = n_distinct(
      Taxon[
        !is.na(Taxon) &
          !Uncertain_identification
      ],
      na.rm = TRUE
    ),
    
    Recorded_species = n_distinct(
      Taxon[Species_level %in% TRUE],
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(veg_richness)

write.csv(
  veg_richness,
  file.path(output_dir, "Veg_richness_summary.csv"),
  row.names = FALSE
)















# Count unique locations where each taxon was recorded

veg_frequency <- veg %>%
  filter(
    !is.na(Taxon),
    !is.na(Point),
    !Uncertain_identification
  ) %>%
  distinct(Hillside, Point, Taxon) %>%
  count(Hillside, Taxon, name = "Locations_recorded") %>%
  left_join(
    veg_richness %>%
      select(Hillside, Recording_locations),
    by = "Hillside"
  ) %>%
  mutate(
    Frequency_percent =
      100 * Locations_recorded / Recording_locations
  )

write.csv(
  veg_frequency,
  file.path(output_dir, "Veg_taxon_frequency.csv"),
  row.names = FALSE
)

# Input: the ten taxa with the highest average (repository-relative path)
# recording frequency across both hillsides

frequency_plot_data <- veg_frequency %>%
  select(Hillside, Taxon, Frequency_percent) %>%
  complete(
    Hillside,
    Taxon,
    fill = list(Frequency_percent = 0)
  )

top_taxa <- frequency_plot_data %>%
  group_by(Taxon) %>%
  summarise(
    Mean_frequency = mean(Frequency_percent),
    .groups = "drop"
  ) %>%
  slice_max(
    Mean_frequency,
    n = 10,
    with_ties = FALSE
  )

frequency_plot_data <- frequency_plot_data %>%
  filter(Taxon %in% top_taxa$Taxon) %>%
  left_join(top_taxa, by = "Taxon") %>%
  mutate(
    Taxon_label = str_to_sentence(Taxon),
    Taxon_label = reorder(
      Taxon_label,
      Mean_frequency
    )
  )

p_vegetation <- ggplot(
  frequency_plot_data,
  aes(
    x = Taxon_label,
    y = Frequency_percent,
    fill = Hillside
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  coord_flip() +
  scale_fill_manual(values = hill_colours) +
  labs(
    x = NULL,
    y = "Vegetation recording locations (%)",
    fill = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "top",
    axis.text.y = element_text(face = "italic")
  )

print(p_vegetation)

ggsave(
  file.path(
    output_dir,
    "Figure_vegetation_composition.png"
  ),
  p_vegetation,
  width = 8,
  height = 6,
  dpi = 300
)
























# Bog vegetation occupies Excel rows 19–56

bog_raw <- read_excel(
  bog_file,
  sheet = "Associated Occurrences",
  range = "A19:AA56",
  col_names = FALSE,
  col_types = "text"
)

bog_veg <- tibble(
  Hillside = "South Hill",
  Source = "Bog vegetation team",
  Event_ID = bog_raw[[1]],
  Occurrence_ID = bog_raw[[2]],
  Habitat_original = bog_raw[[5]],
  Phase1_code = bog_raw[[6]],
  Common_name = bog_raw[[7]],
  DAFOR = bog_raw[[8]],
  Scientific_original = bog_raw[[10]],
  Rank = bog_raw[[18]],
  Point = bog_raw[[19]],
  Latitude = as.numeric(
    str_extract(bog_raw[[20]], "[0-9.]+")
  ),
  Longitude = -as.numeric(
    str_extract(bog_raw[[21]], "[0-9.]+")
  ),
  Target_note = bog_raw[[27]]
) %>%
  fill(Event_ID) %>%
  filter(!is.na(Occurrence_ID)) %>%
  mutate(
    Taxon = clean_taxon(Scientific_original),
    Habitat_group = "Wet modified bog",
    DAFOR = str_to_title(str_squish(DAFOR))
  )

# Summarise plant occurrences and dominant taxa

bog_summary <- bog_veg %>%
  group_by(Taxon) %>%
  summarise(
    Recording_events = n_distinct(Event_ID),
    
    Dominant_events = n_distinct(
      Event_ID[DAFOR == "Dominant"]
    ),
    
    .groups = "drop"
  ) %>%
  arrange(desc(Recording_events))

print(bog_summary, n = Inf)

write.csv(
  bog_summary,
  file.path(output_dir, "Bog_vegetation_summary.csv"),
  row.names = FALSE
)



















# Bog vegetation occupies Excel rows 19–56

bog_raw <- read_excel(
  bog_file,
  sheet = "Associated Occurrences",
  range = "A19:AA56",
  col_names = FALSE,
  col_types = "text"
)

bog_veg <- tibble(
  Hillside = "South Hill",
  Source = "Bog vegetation team",
  Event_ID = bog_raw[[1]],
  Occurrence_ID = bog_raw[[2]],
  Habitat_original = bog_raw[[5]],
  Phase1_code = bog_raw[[6]],
  Common_name = bog_raw[[7]],
  DAFOR = bog_raw[[8]],
  Scientific_original = bog_raw[[10]],
  Rank = bog_raw[[18]],
  Point = bog_raw[[19]],
  Latitude = as.numeric(
    str_extract(bog_raw[[20]], "[0-9.]+")
  ),
  Longitude = -as.numeric(
    str_extract(bog_raw[[21]], "[0-9.]+")
  ),
  Target_note = bog_raw[[27]]
) %>%
  fill(Event_ID) %>%
  filter(!is.na(Occurrence_ID)) %>%
  mutate(
    Taxon = clean_taxon(Scientific_original),
    Habitat_group = "Wet modified bog",
    DAFOR = str_to_title(str_squish(DAFOR))
  )

# Summarise plant occurrences and dominant taxa

bog_summary <- bog_veg %>%
  group_by(Taxon) %>%
  summarise(
    Recording_events = n_distinct(Event_ID),
    
    Dominant_events = n_distinct(
      Event_ID[DAFOR == "Dominant"]
    ),
    
    .groups = "drop"
  ) %>%
  arrange(desc(Recording_events))

print(bog_summary, n = Inf)

write.csv(
  bog_summary,
  file.path(output_dir, "Bog_vegetation_summary.csv"),
  row.names = FALSE
)

























# Import the supplied candidate site boundaries

boundaries <- st_read(kml_file, quiet = TRUE)

boundaries <- st_zm(
  boundaries,
  drop = TRUE,
  what = "ZM"
)

boundaries <- st_transform(boundaries, 27700)

# Extract the seven bog vegetation locations

bog_points <- bog_veg %>%
  distinct(
    Hillside,
    Source,
    Point,
    Habitat_group,
    Latitude,
    Longitude
  ) %>%
  mutate(
    Mappable = !is.na(Latitude) &
      !is.na(Longitude)
  )

# Combine the recording locations from both teams

map_points <- bind_rows(
  veg_points,
  bog_points
) %>%
  filter(Mappable)

# Convert recording coordinates into spatial points

points_sf <- st_as_sf(
  map_points,
  coords = c("Longitude", "Latitude"),
  crs = 4326,
  remove = FALSE
) %>%
  st_transform(27700)

# Identify observations outside candidate site polygons
# Retain these in the audit rather than silently deleting them

points_sf$Within_candidate_boundary <-
  lengths(st_intersects(points_sf, boundaries)) > 0

write.csv(
  st_drop_geometry(points_sf),
  file.path(output_dir, "Habitat_map_points.csv"),
  row.names = FALSE
)

# Generate the map

p_habitat <- ggplot() +
  geom_sf(
    data = boundaries,
    fill = "grey97",
    colour = "#75519B",
    linewidth = 0.8
  ) +
  geom_sf(
    data = points_sf,
    aes(
      colour = Habitat_group,
      shape = Source
    ),
    size = 2.5,
    alpha = 0.9
  ) +
  scale_colour_brewer(palette = "Paired") +
  scale_shape_manual(
    values = c(
      "Vegetation team" = 16,
      "Bog vegetation team" = 17
    )
  ) +
  annotation_scale(location = "bl") +
  annotation_north_arrow(
    location = "tl",
    which_north = "grid",
    style = north_arrow_fancy_orienteering
  ) +
  labs(
    colour = "Recorded habitat",
    shape = "Survey team",
    x = "Easting (m)",
    y = "Northing (m)"
  ) +
  coord_sf(
    crs = st_crs(27700),
    datum = st_crs(27700)
  ) +
  theme_bw(base_size = 11) +
  theme(
    panel.grid.major = element_line(
      colour = "grey90"
    ),
    legend.position = "right"
  )

print(p_habitat)

ggsave(
  file.path(output_dir, "Figure_habitat_observations.png"),
  p_habitat,
  width = 10,
  height = 7,
  dpi = 300
)






















target_notes <- bind_rows(
  veg %>%
    select(
      Hillside,
      Source,
      Point,
      Habitat_group,
      Target_note
    ),
  
  bog_veg %>%
    select(
      Hillside,
      Source,
      Point,
      Habitat_group,
      Target_note
    )
) %>%
  filter(
    !is.na(Target_note),
    Target_note != ""
  ) %>%
  distinct()

write.csv(
  target_notes,
  file.path(output_dir, "Veg_target_notes.csv"),
  row.names = FALSE
)

# Save incidental observations recorded by the vegetation team

incidentals <- read_excel(
  veg_file,
  sheet = "Incidentals"
)

write.csv(
  incidentals,
  file.path(output_dir, "Veg_incidental_observations.csv"),
  row.names = FALSE
)

print(target_notes, n = Inf)


















# Correct species-level classification

veg <- veg %>%
  mutate(
    Species_level =
      !is.na(Taxon) &
      str_to_lower(str_squish(Rank)) == "species" &
      !Taxon %in% c(
        "sphagnum spp.",
        "quercus spp.",
        "rubus fruticosus agg."
      ) &
      !Uncertain_identification
  )

veg_richness <- veg %>%
  group_by(Hillside) %>%
  summarise(
    Observation_rows = n(),
    Recording_locations = n_distinct(
      Point, na.rm = TRUE
    ),
    Recorded_taxa = n_distinct(
      Taxon[
        !is.na(Taxon) &
          !Uncertain_identification
      ],
      na.rm = TRUE
    ),
    Recorded_species = n_distinct(
      Taxon[Species_level %in% TRUE],
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(veg_richness)

write.csv(
  veg_richness,
  file.path(output_dir, "Veg_richness_summary2.csv"),
  row.names = FALSE
)
















bog_veg <- bog_veg %>%
  mutate(
    Taxon = recode(
      Taxon,
      "succisia pratensis" = "succisa pratensis"
    )
  )

bog_summary <- bog_veg %>%
  group_by(Taxon) %>%
  summarise(
    Recording_events = n_distinct(Event_ID),
    Dominant_events = n_distinct(
      Event_ID[DAFOR == "Dominant"]
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(Recording_events))

print(bog_summary, n = Inf)

write.csv(
  bog_summary,
  file.path(output_dir, "Bog_vegetation_summary.csv"),
  row.names = FALSE
)









# Match each observation to its assigned hillside

name_col <- grep(
  "^name$",
  names(boundaries),
  ignore.case = TRUE,
  value = TRUE
)[1]

boundary_names <- tolower(
  as.character(boundaries[[name_col]])
)

assigned_site <- match(
  ifelse(
    points_sf$Hillside == "North Hill",
    "northern plot",
    "southern plot"
  ),
  boundary_names
)

stopifnot(!anyNA(assigned_site))

# Calculate distance to assigned candidate site

distance_matrix <- st_distance(
  points_sf,
  boundaries
)

points_sf$Distance_to_assigned_site_m <-
  as.numeric(
    distance_matrix[
      cbind(
        seq_len(nrow(points_sf)),
        assigned_site
      )
    ]
  )

# Retain spatially uncertain observations in the audit

outside_points <- points_sf %>%
  filter(Distance_to_assigned_site_m > 100)

print(
  st_drop_geometry(outside_points) %>%
    select(
      Hillside,
      Point,
      Habitat_group,
      Distance_to_assigned_site_m
    )
)

write.csv(
  st_drop_geometry(points_sf),
  file.path(output_dir, "Habitat_map_points_audit.csv"),
  row.names = FALSE
)

# Update only the point layer of the existing map

p_habitat$layers[[2]]$data <- points_sf %>%
  filter(Distance_to_assigned_site_m <= 100)

print(p_habitat)

ggsave(
  file.path(
    output_dir,
    "Figure_habitat_observations_v2.png"
  ),
  p_habitat,
  width = 10,
  height = 7,
  dpi = 300
)















