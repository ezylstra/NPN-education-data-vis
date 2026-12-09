# Download status and intensity data
# For now, just a simple subset

library(dplyr)
library(stringr)
library(lubridate)
library(rnpn)

# First, find some LPPs
lpps <- npn_groups() %>% data.frame()
network_ids <- lpps %>%
  filter(str_detect(network_name, "ABQ|McDowell|Tucson Botanical")) %>%
  pull(network_id)

# Then download data for those LPPs in 2024-2025
si_dl <- npn_download_status_data(
  request_source = "erinz",
  years = 2024:2025,
  network_ids = network_ids,
  additional_fields = c("observedby_person_id",
                        "partner_group",
                        "site_name",
                        "pheno_class_id",
                        "plant_nickname")) %>% 
  data.frame()

# Filter out animals & sites visited rarely
# Filter out unknown status observations
# Remove unnecessary columns
si <- si_dl %>%
  filter(kingdom == "Plantae") %>%
  filter(phenophase_status != -1) %>%
  group_by(site_id) %>%
  mutate(nobs = n()) %>%
  ungroup() %>%
  filter(nobs > 100) %>%
  select(-c(nobs, update_datetime, elevation_in_meters, genus, species,
            kingdom, intensity_category_id, intensity_value, 
            abundance_value)) %>%
  data.frame()

# Simplify lpp/partner group names
si <- si %>%
  mutate(lpp = case_when(
    str_detect(partner_group, "ABQ") ~ "ABQ BioPark",
    str_detect(partner_group, "McDowell") ~ "McDowell",
    .default = partner_group
  )) %>%
  select(-partner_group)

# Remove some phenophases or species?
count(si, common_name)
si %>%
  group_by(phenophase_description) %>%
  summarize(nspp = n_distinct(common_name),
            nobs = n(),
            npos = sum(phenophase_status)) %>%
  mutate(proppos = round(npos/nobs, 2)) %>%
  data.frame()

# Remove a couple and remove parenthetical bits of phenophase descriptions
si <- si %>%
  filter(!phenophase_description %in% c("Early season leaf expansion",
                                        "Pollen release (flowers)")) %>%
  mutate(phenophase_description = str_remove_all(phenophase_description, "\\s*\\(.*?\\)") %>%
           str_trim())

# Save this data to file
# write.csv(si, "data/lpp3-si.csv", row.names = FALSE)

