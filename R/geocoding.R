library(tidyverse)
library(lubridate)
library(glue)
library(tidygeocoder)
library(sf)
library(terra)
library(wisconsink12)

# GEOCODING

files <- list.files("imports/school_dirs")

# directory exports to include, by the date stamp in the file names.
# Each export becomes one school year in the geocodes table
# (20250708 = 2025-26, 20261216 = 2026-27). Add new exports here.
dir_dates <- c("20250708", "20261216")
do_files <- files[which(str_detect(files, paste(dir_dates, collapse = "|")))]

dirs <- map_df(do_files, function(f) {
  # construct file name
  fn <- paste0("imports/school_dirs/", f)
  
  # get school year from file name
  date_f <- str_extract(f, "\\d{8}") |> 
    ymd()
  
  if (month(date_f) < 7) {
    school_year <- glue("{year(date_f)-1}-{year(date_f )-2000}")
  } else {
    school_year <- glue("{year(date_f)}-{year(date_f)+1-2000}")
  }
  
  
  # read everything as text so files from different years bind cleanly
  d <- read_csv(fn, name_repair = janitor::make_clean_names,
                col_types = cols(.default = col_character())) |> 
    mutate(school_year = school_year,
           # note that I haven't geocoded with this corrected for Private school
           # coding, I fixed it after the fact.
           district_code = ifelse(str_detect(organization_type, "Private"),
                                  "0000",
                                  lea_code),
           school_code = str_pad(school_code, side = "left", pad = "0", width = 4),
           dpi_true_id = glue("{district_code}_{school_code}")) |> 
    select(-c(school_code, lea_code, district_code)) |> 
    select(school_year, dpi_true_id, everything())
  
  if (!length(unique(d$dpi_true_id)) == nrow(d)) {
    stop("School codes aren't unique!")
  }
  return(d)
})

added <- dirs |> 
  mutate(address2 = paste(address, city, state, sep = ", ") |> 
           paste(zip))

# main.R reads this file to build the geocodes table
# (the "2023-24" in the name is historical). It holds one row per
# school per school year, for the directory exports listed above.
geo_file <- "imports/wi_schools_geocoded_2023-24.rda"

clean_types <- function(x) {
  x |>
    mutate(across(c(school_year, dpi_true_id, zip), as.character))
}

prev <- read_rds(geo_file) |>
  clean_types()

# addresses that already have coordinates are not geocoded again
located <- prev |>
  filter(!is.na(lat)) |>
  distinct(address2, .keep_all = TRUE) |>
  select(address2, lat, long)

to_geocode <- added |>
  distinct(address2) |>
  anti_join(located, by = "address2")

nrow(to_geocode)

# geocode() errors on an empty table, so skip it when every address
# already has coordinates
if (nrow(to_geocode) > 0) {
  gc_new <- to_geocode |>
    geocode(address = address2,
            method = "arcgis")
} else {
  gc_new <- tibble(address2 = character(), lat = numeric(), long = numeric())
}

all_located <- bind_rows(located, gc_new)

geo_out <- added |>
  left_join(all_located, by = "address2") |>
  select(school_year,
         dpi_true_id,
         lat,
         long,
         address:county,
         address2,
         phone_number,
         website_url,
         email) |>
  clean_types()

# ---- fill gaps from the nearest year ----------------------------------------
# A school can be missing from one year's directory export: it opened after
# the export was pulled, or its ID changed between exports (Rocketship Stellar
# is 8027_8136 in the July 2025 export and 8002_8136 on its 2025-26 report
# card). For any school with coordinates in one year but not another, copy the
# row from the nearest year (the later year when two are equally near).
# Filled rows are marked in `filled_from`. This assumes the school was at the
# same address in that neighboring year.

start_year <- function(x) as.integer(str_sub(x, 1, 4))

have <- geo_out |>
  filter(!is.na(lat))

need <- expand_grid(school_year = unique(geo_out$school_year),
                    dpi_true_id = unique(geo_out$dpi_true_id)) |>
  anti_join(have, by = c("school_year", "dpi_true_id"))

filled <- need |>
  inner_join(have |> rename(filled_from = school_year),
             by = "dpi_true_id", relationship = "many-to-many") |>
  mutate(years_apart = abs(start_year(school_year) - start_year(filled_from))) |>
  group_by(school_year, dpi_true_id) |>
  arrange(years_apart, desc(filled_from), .by_group = TRUE) |>
  slice(1) |>
  ungroup() |>
  select(all_of(names(geo_out)), filled_from)

geo_out <- geo_out |>
  anti_join(filled, by = c("school_year", "dpi_true_id")) |>
  mutate(filled_from = NA_character_) |>
  bind_rows(filled) |>
  arrange(school_year, dpi_true_id)

# rows filled from another year, by year
filled |> count(school_year, filled_from)

# one row per school per school year
stopifnot(!any(duplicated(geo_out[c("school_year", "dpi_true_id")])))

count(geo_out, school_year)

# schools that could not be geocoded
geo_out |>
  filter(is.na(lat)) |>
  select(school_year, dpi_true_id, address2)

saveRDS(geo_out, geo_file)


# OLD CODE

# gc <- read_rds("imports/wi_schools_geocoded_all_data_2023-24.rda")
# 
# # fix private schools
# gc <- gc |> 
#   mutate(dpi_true_id = case_when(
#     organization_type == "Private School" ~ str_replace(
#       dpi_true_id, "^\\d{4}", "0000"
#     ), 
#     TRUE ~ dpi_true_id))
# 
# saveRDS(gc, "imports/wi_schools_geocoded_all_data_2023-24_good_ids.rda")
# 
# gc |> 
#   filter(is.na(lat))
# 
# gc |>
#   select(school_year,
#          dpi_true_id,
#          lat,
#          long) |>
#   saveRDS("imports/wi_schools_geocoded_2023-24.rda")
# 
# 
# # below was previous method
# # gc <- dirs |> 
# #   geocode(address = address, method = "census")
# # 
# # missed <- gc |> 
# #   filter(is.na(lat))
# # 
# # gc1 <- gc
# # 
# # for (i in 1:5) {
# #   gc1 <- bind_rows(gc1 |> filter(!is.na(lat)),
# #                   gc1 |> 
# #                     filter(is.na(lat)) |> 
# #                     select(-c(lat, long)) |> 
# #                     geocode(address = address, method = "census"))
# # }
# # 
# # gc_osm <- gc1 |> 
# #   filter(is.na(lat)) |> 
# #   select(-c(lat, long)) |> 
# #   geocode(address = address, method = "osm")
# # 
# # gc_osm1 <- gc_osm
# # 
# # for (i in 1:5) {
# #   gc_osm1 <- bind_rows(gc_osm1 |> filter(!is.na(lat)),
# #                        gc_osm1 |> 
# #                      filter(is.na(lat)) |> 
# #                      select(-c(lat, long)) |> 
# #                      geocode(address = address, method = "census"))
# # }
# # 
# # again <- gc_osm1 |> 
# #   filter(is.na(lat)) |> 
# #   select(-c(lat, long)) |> 
# #   geocode_combine(queries = list(list(method = "arcgis")),
# #                   global_params = list(address = "address"))
# # 
# # nrow(again |> filter(is.na(lat)))
# # 
# # all <- gc1 |> 
# #   filter(!is.na(lat)) |> 
# #   bind_rows(gc_osm1) |> 
# #   filter(!is.na(lat)) |> 
# #   bind_rows(again)
# # 
# # length(unique(all$dpi_true_id))
# # sum(is.na(all$lat))
# # 
# # 
# # # VISUALIZING
# # 
# # hq <- left_join(all, wisconsink12::report_cards |> 
# #                   filter(school_year == "2021-22") |> 
# #                   select(dpi_true_id, overall_score)) |> 
# #   filter(overall_score >= 70.0)
# # 
# # 
# # all_sf <- st_as_sf(hq, coords = c("long", "lat"), crs = 4326)
# # 
# # mke <- st_read("../shapefiles/milwaukee_citylimit/citylimit.shp") 
# # 
# # all_sf <- st_transform(all_sf, crs = st_crs(mke))
# # 
# # wi <- spData::us_states |> 
# #   filter(NAME == "Wisconsin") |> 
# #   st_transform(crs = st_crs(all_sf))
# # 
# # sv <- voronoi(vect(all_sf$geometry)) |> 
# #   st_as_sf() 
# # 
# # sv <- st_intersection(st_transform(wi, st_crs(mke)), sv)
# # mke_int <- sv |> 
# #   st_intersects(mke)
# # 
# # ind <- map_dbl(mke_int, function(i) {
# #   if (length(i) > 0) {
# #     return(i)
# #   } else {
# #     return(0)
# #   }
# # })
# # 
# # dd <- sv[which(ind == 1),] |> 
# #   mutate(area = as.numeric(st_area(geometry)) / 2.788e7)
# # 
# # 
# # dd |> 
# #   ggplot() +
# #   geom_sf(aes(fill = area)) +
# #   geom_sf(data = mke, fill = NA, color = "red") +
# #   theme_void()
