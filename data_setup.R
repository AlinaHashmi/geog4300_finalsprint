# This code is just for reference. You don't need to run it for the assignment.
# It loads downloaded inaturalist data and aggregates it.
# The code for the GEE data is also linked at the bottom.

library(tidyverse)
library(sf)

inat<-read_csv("data/observations-821442.csv") %>%
  filter(is.na(latitude)==F & is.na(longitude)==F) %>%
  st_as_sf(coords=c("longitude","latitude"),crs=4326,remove=F)

aus_bound<-st_read("data/australia_level4_boundaries.gpkg") %>%
  select(SA4_CODE21,SA4_NAME21,STE_NAME21) %>%
  rename(geometry=geom) %>%
  st_transform(4326)

inat_st<-inat %>%
  st_join(aus_bound,join=st_within) %>%
  filter(is.na(STE_NAME21)==F)

inat_all<-inat_st %>%
  st_set_geometry(NULL) %>%
  count(common_name) %>%
  filter(n>100)

inat_agg<-inat_st %>%
  st_set_geometry(NULL) %>%
  mutate(common_name=if_else(common_name %in% inat_all$common_name,
                             common_name,"Other")) %>%
  count(common_name,SA4_CODE21,SA4_NAME21,STE_NAME21) %>%
  group_by(SA4_CODE21,SA4_NAME21,STE_NAME21) %>%
  mutate(total=sum(n),
         pct=round(n/total*100,2)) %>%
  select(-n) %>%
  pivot_wider(names_from=common_name,values_from=pct,values_fill=0) %>%
  filter(total>9)

write_csv(inat_agg,"data/species_count_inat.csv")

# Code for the climate data is available at this Google Earth Engine script:
# https://code.earthengine.google.com/495946a8d3fcee6fa4450e114bd03f0e
