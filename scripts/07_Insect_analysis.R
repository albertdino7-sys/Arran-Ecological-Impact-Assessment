# Daytime invertebrate and moth samples, habitat comparisons and taxonomic screening.
# Run from the repository root. Inputs are unchanged; paths and output locations are portable.
output_dir <- "outputs/terrestrial_invertebrates"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)

# Input: COMBINED INSECT DATA COPY 2.xlsx (repository-relative path)
insect_file <- "data/raw/terrestrial_invertebrates/COMBINED INSECT DATA COPY 2.xlsx"

insect_events_raw <- read_excel(
  insect_file,
  sheet = "Sampling Events"
)

insect_occ_raw <- read_excel(
  insect_file,
  sheet = "Associated Occurrences"
)

# Clean the sampling-event identifiers
insect_events <- insect_events_raw %>%
  filter(!is.na(eventID)) %>%
  mutate(
    eventID = str_squish(eventID)
  )

# Clean occurrence records
insect_occ <- insect_occ_raw %>%
  mutate(
    eventID = str_squish(eventID),
    eventID = na_if(eventID, "")
  ) %>%
  fill(eventID, .direction = "down") %>%
  transmute(
    eventID,
    occurrenceID,
    Scientific_name = str_squish(scientificName),
    Taxon_rank = str_to_lower(str_squish(taxonRank)),
    Individuals = as.numeric(organismQuantity),
    Status = str_to_lower(occurrenceStatus)
  ) %>%
  filter(!is.na(occurrenceID)) %>%
  mutate(
    # Correct clear spelling errors
    Scientific_name = recode(
      Scientific_name,
      "Aranae" = "Araneae"
    ),
    
    # Correct inconsistent higher taxonomic ranks
    Taxon_rank = case_when(
      Scientific_name == "Arachnida" ~ "class",
      Scientific_name == "Hemiptera" ~ "order",
      TRUE ~ Taxon_rank
    ),
    
    Hillside = case_when(
      str_starts(eventID, "NS-") ~ "North Hill",
      str_starts(eventID, "SS-") ~ "South Hill",
      TRUE ~ NA_character_
    ),
    
    Method = case_when(
      str_detect(eventID, "-MT-") ~ "Moth trapping",
      str_detect(eventID, "-SN-") ~ "Daytime sampling"
    ),
    
    Habitat_code = str_extract(
      eventID,
      "(BG|AG|B|H|S|W)(?=[0-9]+$)"
    ),
    
    Habitat = recode(
      Habitat_code,
      "B" = "Bracken",
      "AG" = "Acid grassland",
      "H" = "Heathland",
      "BG" = "Bog",
      "S" = "Scrub",
      "W" = "Woodland"
    )
  )

# Check events missing from sampling metadata
insect_missing_events <- insect_occ %>%
  distinct(eventID, Hillside, Method, Habitat) %>%
  anti_join(insect_events, by = "eventID")

print(insect_missing_events)

# Check duplicated occurrence identifiers
insect_occ %>%
  group_by(occurrenceID) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  print()











# Retain all daytime sampling points,
# including the point with zero detections

day_events <- insect_occ %>%
  filter(Method == "Daytime sampling") %>%
  distinct(eventID, Hillside, Habitat)

# Retain positive occurrence records
day_occ <- insect_occ %>%
  filter(
    Method == "Daytime sampling",
    Status == "present",
    Individuals > 0,
    !is.na(Scientific_name)
  )

# Calculate sampling effort
day_effort <- day_events %>%
  count(
    Hillside,
    name = "Sampling_points"
  )

# Calculate descriptive summaries
day_summary <- day_occ %>%
  group_by(Hillside) %>%
  summarise(
    Total_individuals = sum(Individuals),
    
    Recorded_taxa = n_distinct(Scientific_name),
    
    Identified_species = n_distinct(
      Scientific_name[Taxon_rank == "species"]
    ),
    
    .groups = "drop"
  ) %>%
  left_join(day_effort, by = "Hillside") %>%
  mutate(
    Mean_individuals_per_point = round(
      Total_individuals / Sampling_points,
      2
    )
  )

print(day_summary)











# Calculate sampling points per habitat
habitat_effort <- day_events %>%
  count(
    Hillside,
    Habitat,
    name = "Sampling_points"
  )

# Summarise records by habitat
habitat_summary <- day_occ %>%
  group_by(Hillside, Habitat) %>%
  summarise(
    Total_individuals = sum(Individuals),
    
    Recorded_taxa = n_distinct(
      Scientific_name
    ),
    
    Identified_species = n_distinct(
      Scientific_name[Taxon_rank == "species"]
    ),
    
    .groups = "drop"
  ) %>%
  left_join(
    habitat_effort,
    by = c("Hillside", "Habitat")
  ) %>%
  mutate(
    Mean_individuals_per_point = round(
      Total_individuals / Sampling_points,
      2
    )
  )

print(habitat_summary)














day_occ <- day_occ %>%
  mutate(
    Broad_group = case_when(
      
      Scientific_name == "Ixodida" ~
        "Ticks",
      
      Scientific_name %in% c(
        "Arachnida", "Araneae",
        "Opiliones", "Odiellus spinosus",
        "Paroligolophus agrestis",
        "Tetranychidae"
      ) ~ "Other arachnids",
      
      Scientific_name %in% c(
        "Diptera", "Chironomidae",
        "Culicidae", "Tipulidae",
        "Psychodidae", "Sepsidae",
        "Sepsis", "Syrphidae",
        "Scatopse notata",
        "Mesembrina meridiana"
      ) ~ "Flies",
      
      Scientific_name %in% c(
        "Hemiptera", "Aphididae",
        "Cicadellidae", "Delphacidae",
        "Miridae", "Neophilaenus",
        "Nabis ericetorum",
        "Orthotylus ericetorum",
        "Stygnocoris sabulosus",
        "Acanthosoma haemorrhoidale",
        "Euceraphis betulae",
        "Aphrophora alni"
      ) ~ "True bugs",
      
      Scientific_name %in% c(
        "Coleoptera",
        "Chrysomelidae alticini",
        "Staphylinidae",
        "Lochmaea suturalis"
      ) ~ "Beetles",
      
      Scientific_name %in% c(
        "Lepidoptera",
        "Eupithecia centaureata",
        "Gymnoscelis rufifasciata",
        "Macrothylacia rubi",
        "Xestia agathina"
      ) ~ "Butterflies and moths",
      
      Scientific_name %in% c(
        "Hymenoptera", "Braconidae",
        "Formicidae", "Gelis"
      ) ~ "Ants, bees and wasps",
      
      Scientific_name == "Collembola" ~
        "Springtails",
      
      TRUE ~ "Other or unresolved"
    )
  )

# Check classification of all taxa
insect_taxon_classification <- day_occ %>%
  distinct(
    Scientific_name,
    Taxon_rank,
    Broad_group
  ) %>%
  arrange(
    Broad_group,
    Scientific_name
  )

print(insect_taxon_classification, n = Inf)

# Summarise broad taxonomic groups
insect_group_summary <- day_occ %>%
  group_by(
    Hillside,
    Broad_group
  ) %>%
  summarise(
    Total_individuals = sum(Individuals),
    Detection_points = n_distinct(eventID),
    .groups = "drop"
  ) %>%
  complete(
    Hillside,
    Broad_group,
    fill = list(
      Total_individuals = 0,
      Detection_points = 0
    )
  ) %>%
  left_join(
    day_effort,
    by = "Hillside"
  ) %>%
  mutate(
    Mean_individuals_per_point =
      Total_individuals / Sampling_points,
    
    Recording_frequency =
      100 * Detection_points / Sampling_points
  )

print(insect_group_summary, n = Inf)

















# Order groups by overall mean count
group_order <- insect_group_summary %>%
  group_by(Broad_group) %>%
  summarise(
    Overall_mean = mean(
      Mean_individuals_per_point
    ),
    .groups = "drop"
  ) %>%
  arrange(Overall_mean) %>%
  pull(Broad_group)

insect_plot_data <- insect_group_summary %>%
  mutate(
    Broad_group = factor(
      Broad_group,
      levels = group_order
    ),
    
    Hillside = factor(
      Hillside,
      levels = c("North Hill", "South Hill")
    )
  )

figure_insects <- ggplot(
  insect_plot_data,
  aes(
    x = Broad_group,
    y = Mean_individuals_per_point,
    fill = Hillside
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "North Hill" = "#4477AA",
      "South Hill" = "#CC6677"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = "Mean recorded individuals per sampling point",
    fill = NULL
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "top",
    axis.text = element_text(colour = "black"),
    axis.title = element_text(colour = "black")
  )

print(figure_insects)

ggsave(
  "outputs/terrestrial_invertebrates/Figure_terrestrial_invertebrate_composition.png",
  figure_insects,
  width = 9,
  height = 6,
  dpi = 300,
  bg = "white"
)


















# Recorded moth taxa in the trapping dataset

moth_names <- c(
  "Athetis hospes",
  "Celypha lacunana",
  "Phiaris palustrana",
  "Anchoscelis lunosa",
  "Phlogophora meticulosa",
  "Noctua pronuba",
  "Eugnorisma glareosa",
  "Aporophyla nigra",
  "Gortyna flavago",
  "Xestia xanthographa",
  "Colostygia pectinataria",
  "Rivula sericealis",
  "Chloroclysta siterata",
  "Xestia c-nigrum",
  "Denticucullus pygmina",
  "Ennomos alniaria",
  "Photedes minima",
  "Noctua comes",
  "Dysstroma truncata truncata",
  "Agonopterix yeatiana",
  "Acleris aspersana"
)

moth_trap_occ <- insect_occ %>%
  filter(
    Method == "Moth trapping",
    Status == "present",
    Individuals > 0
  ) %>%
  mutate(
    Catch_type = if_else(
      Scientific_name %in% moth_names,
      "Moth",
      "Non-moth bycatch"
    ),
    
    # Summarise the subspecies record
    # at species level
    Species_name = recode(
      Scientific_name,
      "Dysstroma truncata truncata" =
        "Dysstroma truncata"
    )
  )

# Summary of moths and bycatch
moth_summary <- moth_trap_occ %>%
  group_by(Hillside) %>%
  summarise(
    Total_catch = sum(Individuals),
    
    Moth_individuals = sum(
      Individuals[Catch_type == "Moth"]
    ),
    
    Moth_species = n_distinct(
      Species_name[Catch_type == "Moth"]
    ),
    
    Non_moth_individuals = sum(
      Individuals[Catch_type == "Non-moth bycatch"]
    ),
    
    .groups = "drop"
  )

print(moth_summary)

# Species-specific moth counts
moth_species_summary <- moth_trap_occ %>%
  filter(Catch_type == "Moth") %>%
  group_by(Hillside, Species_name) %>%
  summarise(
    Individuals = sum(Individuals),
    .groups = "drop"
  ) %>%
  arrange(
    Hillside,
    desc(Individuals)
  )

print(moth_species_summary, n = Inf)















# Input: taxon-designations-20260609.xlsx (repository-relative path)
jncc_file <- "data/raw/desk_based/taxon-designations-20260609.xlsx"

jncc_insects <- read_excel(
  jncc_file,
  sheet = "Master List",
  skip = 1
)

# Prepare species-level invertebrate records
insect_species_screen <- insect_occ %>%
  filter(
    Individuals > 0,
    Taxon_rank == "species"
  ) %>%
  mutate(
    Scientific_name = recode(
      Scientific_name,
      "Dysstroma truncata truncata" =
        "Dysstroma truncata"
    )
  ) %>%
  distinct(
    Hillside,
    Method,
    Scientific_name
  ) %>%
  mutate(
    Match_name = str_to_lower(
      Scientific_name
    )
  )

# Prepare both recommended and designated names
jncc_lookup <- jncc_insects %>%
  select(
    `Recommended taxon name`,
    `Designated name`,
    `Reporting category`,
    Designation,
    `Designation abbreviation`,
    Source
  ) %>%
  pivot_longer(
    cols = c(
      `Recommended taxon name`,
      `Designated name`
    ),
    names_to = "Name_type",
    values_to = "Match_name"
  ) %>%
  mutate(
    Match_name = str_to_lower(
      str_squish(Match_name)
    )
  ) %>%
  filter(!is.na(Match_name)) %>%
  select(-Name_type) %>%
  distinct()

# Match species against JNCC designations
insect_conservation_matches <-
  insect_species_screen %>%
  inner_join(
    jncc_lookup,
    by = "Match_name",
    relationship = "many-to-many"
  ) %>%
  select(-Match_name) %>%
  distinct() %>%
  arrange(
    Hillside,
    Scientific_name
  )

print(insect_conservation_matches, n = Inf)















dir.create(
  "outputs/terrestrial_invertebrates",
  showWarnings = FALSE
)

write.csv(
  day_summary,
  "outputs/terrestrial_invertebrates/Daytime_summary.csv",
  row.names = FALSE
)

write.csv(
  habitat_summary,
  "outputs/terrestrial_invertebrates/Habitat_summary.csv",
  row.names = FALSE
)

write.csv(
  insect_group_summary,
  "outputs/terrestrial_invertebrates/Broad_group_summary.csv",
  row.names = FALSE
)

write.csv(
  insect_taxon_classification,
  "outputs/terrestrial_invertebrates/Taxonomic_classification.csv",
  row.names = FALSE
)

write.csv(
  insect_missing_events,
  "outputs/terrestrial_invertebrates/Missing_event_metadata.csv",
  row.names = FALSE
)

write.csv(
  moth_summary,
  "outputs/terrestrial_invertebrates/Moth_summary.csv",
  row.names = FALSE
)

write.csv(
  moth_species_summary,
  "outputs/terrestrial_invertebrates/Moth_species_summary.csv",
  row.names = FALSE
)

write.csv(
  insect_conservation_matches,
  "outputs/terrestrial_invertebrates/Invertebrate_conservation_matches.csv",
  row.names = FALSE
)

ggsave(
  "outputs/terrestrial_invertebrates/Figure_terrestrial_invertebrate_composition.png",
  figure_insects,
  width = 9,
  height = 6,
  dpi = 300,
  bg = "white"
)





