## données : https://www.data.gouv.fr/datasets/contours-des-cantons-electoraux-departementaux-2015?tab=metadata&resource_id=eb8e3a53-4900-4bb5-9064-fc0ed5a8a4a5
library(dplyr)

cantons <- st_make_valid(cantons)

# vérification : doit renvoyer TRUE
all(st_is_valid(cantons))

cantons <- st_read("CANTON_FRANCE_region.shp", options = "ENCODING=UTF-8")
st_crs(cantons) 

cantons <- st_transform(cantons, 2154) |> 
  filter(DEP %in% c("44", "35", "22", "29", "56"))|>
  mutate(code_canton = paste0(DEP, CT))

write.csv(cantons, "~/Downloads/cantons.csv", row.names = FALSE)

dvf <- read.csv2("dvf 2.csv", fileEncoding = "UTF-8")
dvf$id_row <- seq_len(nrow(dvf))

dvf_sf <- dvf |>
  filter(!is.na(geompar_x), !is.na(geompar_y)) |>
  st_as_sf(coords = c("geompar_x", "geompar_y"), crs = 2154, remove = FALSE)

joint <- st_join(dvf_sf, cantons[, c("code_canton", "NOMCT")], join = st_within) |>
  st_drop_geometry() |>
  select(id_row, code_canton, NOMCT)

manq <- dvf_sf[dvf_sf$id_row %in% joint$id_row[is.na(joint$code_canton)], ]
if (nrow(manq) > 0) {
  proche <- st_nearest_feature(manq, cantons)
  joint$code_canton[match(manq$id_row, joint$id_row)] <- cantons$code_canton[proche]
  joint$NOMCT[match(manq$id_row, joint$id_row)]       <- cantons$NOMCT[proche]
}

dvf <- left_join(dvf, joint, by = "id_row") |>
  rename(canton = NOMCT)

sum(is.na(dvf$code_canton))

##3 789 observations sans canton car pas de coordonnées géographiques sur ces dernières

dvf <- dvf |> 
  select(-id_row)

write.csv(dvf, "dvf_3.csv", row.names = FALSE)
