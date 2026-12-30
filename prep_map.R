library(sf); library(dplyr)   # install.packages("sf") first
sf_use_s2(FALSE)

dir.create("data-raw", showWarnings = FALSE)
options(timeout = 600)
for (ext in c("shp", "shx", "dbf", "prj"))
  download.file(paste0("https://raw.githubusercontent.com/datameet/maps/master/States/Admin2.", ext),
                paste0("data-raw/Admin2.", ext), mode = "wb")

parts <- st_read("data-raw/Admin2.shp") |> st_make_valid() |>
  st_cast("MULTIPOLYGON") |> st_cast("POLYGON")
xy <- st_coordinates(st_point_on_surface(st_geometry(parts)))

states <- parts |>
  mutate(`State Name` = case_when(
    grepl("Daman", ST_NM) & xy[, 1] > 72.9 & xy[, 2] < 20.36 ~ "Dadra and Nagar Ha",
    grepl("Daman", ST_NM) ~ "Daman and Diu",
    ST_NM %in% c("Jammu & Kashmir", "Ladakh") ~ "Jammu and Kashmir",
    ST_NM == "Andaman & Nicobar" ~ "Andaman and Nicoba",
    ST_NM == "Chhattisgarh" ~ "Chhatisgarh",
    TRUE ~ ST_NM)) |>
  group_by(`State Name`) |> summarise() |>
  st_transform(7755) |> st_simplify(dTolerance = 1000) |> st_transform(4326)

saveRDS(states, "data/states.rds")