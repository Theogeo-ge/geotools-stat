library(sf)
library(terra)
library(dplyr)

cant <- st_read("C:/Users/lenovo/Desktop/SDV/input/CAD_LIMITES_POLY.shp")
mn5 <- st_read("C:/Users/lenovo/Desktop/SDV/input/SIPV_MN_CARTO_5.shp")
commune <- st_read("C:/Users/lenovo/Desktop/SDV/input/CAD_COMMUNE.shp")

names(mn5)

table(mn5$CAT_MN_10)
commune_exo <- commune %>% filter(COMMUNE %in% c("Satigny","Meyrin","Dardagny"))
plot(commune_exo)


library(rinat)

cant <- st_bbox(st_transform(cant, 4326))

inat <- get_inat_obs(
  taxon_name = "Aves",
  quality    = "research",   # observations validées par la communauté
  bounds     = c(bbox["ymin"], bbox["xmin"], bbox["ymax"], bbox["xmax"]),
  year       = 2024,
  maxresults = 1000
)

# les observations en objet `sf` 

oiseaux <- inat %>%
  select(id, scientific_name, common_name, observed_on, positional_accuracy,
         longitude, latitude) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)

# verification 

st_crs(oiseaux)
table(st_geometry_type(oiseaux))

library(mapview)

mapview(oiseaux)

table(st_is_valid(oiseaux))

st_write(oiseaux,"C:/Users/lenovo/Desktop/class1/book GTS/geotools-stat/data/oiseaux.gpkg", delete_layer = TRUE)


# -----------------------------------------------------------------------------------------------------------

{r}
tab <- mn_satigny %>% 
  mutate(surface = as.numeric(st_area(geometry)) / 1e6) %>% 
  st_drop_geometry() %>% 
  group_by(CAT_MN_5) %>% 
  summarise(surface_km2 = round(sum(surface), 3)) %>% 
  mutate(pourcentage = round(100 * surface_km2 / sum(surface_km2), 1)) %>% 
  arrange(desc(pourcentage))
tab

{r}
satigny <- commune %>% 
  filter(COMMUNE == "Satigny")

mn_satigny <- mn5_poly %>% 
  st_filter(satigny, .predicate = st_within)

plot(mn_satigny)

{r}
library(sf)

mn5 <- st_read("C:/Users/lenovo/Desktop/SDV/input/SIPV_MN_CARTO_5.shp")
commune <- st_read("C:/Users/lenovo/Desktop/SDV/input/CAD_COMMUNE.shp")
names(mn5)
ncol(mn5)
dim(mn5)


mn5 <- mn5 %>%
  mutate(groupe = case_when(
    CAT_MN_10 %in% c("Autres forêts", "Chênaies", "Chênaies artificialisées",
                     "Forêts inondables", "Hêtraies", "Pinèdes ouvertes",
                     "Plantations d'arbres") ~ "Forêts",
    CAT_MN_10 %in% c("Arbres isolés et alignements", "Bosquets urbains",
                     "Haies, buissons et ronciers",
                     "Lisières et formations préforestières") ~ "Arbres et boisements hors forêt",
    CAT_MN_10 %in% c("Milieux herbacés extensifs", "Prairies sèches") ~ "Prairies extensives",
    CAT_MN_10 %in% c("Grandes cultures et flore des champs",
                     "Cultures maraîchères et potagers", "Pépinières",
                     "Milieux herbacés intensifs") ~ "Cultures et prairies intensives",
    CAT_MN_10 %in% c("Vignes", "Vergers") ~ "Vignes et vergers",
    CAT_MN_10 %in% c("Bas-marais", "Prairies humides", "Roselières",
                     "Eaux calmes végétalisées", "Végétations des rivages",
                     "Saulaies buissonnantes") ~ "Milieux humides",
    CAT_MN_10 == "Eaux" ~ "Eaux",
    CAT_MN_10 %in% c("Glariers", "Gravières", "Sols et substrats nus",
                     "Rudérales et jachères") ~ "Milieux pionniers et sols nus",
    CAT_MN_10 == "Gazons et massifs entretenus" ~ "Espaces verts urbains",
    CAT_MN_10 %in% c("Bâtiments", "Routes", "Voies ferrées",
                     "Autres surfaces dures") ~ "Surfaces imperméables"
  ))

table(mn5$groupe, useNA = "always")   # aucun NA = tout a été classé

mn5_leger <- mn5 %>%
  st_make_valid() %>%
  group_by(groupe) %>%
  summarise() %>%                 # fusion par groupe
  st_cast("MULTIPOLYGON") %>%
  st_cast("POLYGON") %>%          # une ligne par tache continue
  mutate(id = row_number()) %>%
  select(id, groupe)

nrow(mn5_leger)
table(mn5_leger$groupe)

table(st_geometry_type(mn5_leger))
table(st_is_valid(mn5_leger))

mapview(mn5_leger)


st_write(mn5_leger, "C:/Users/lenovo/Desktop/class1/book GTS/geotools-stat/data/mn_exo.gpkg")


library(stinteract)
install.packages("stinteract")


library(mapview)
library(mapedit)
zone <- drawFeatures()
