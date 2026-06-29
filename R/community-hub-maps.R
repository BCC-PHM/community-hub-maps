library(BSol.mapR)
library(readxl)
library(dplyr)
library(janitor)
library(tmap)

data <- read_excel("data/Birmingham community hubs.xlsx",
                   sheet = "Hub mapping") %>%
  clean_names() %>%
  filter(
    postcode != "Not stated"
  ) %>%
  mutate(
    Category = stringr::str_to_sentence(type_of_hub_category),
    Name = hubs_under_each_category,
    Postcode = postcode
  ) %>%
  left_join(
    WM_Postcodes,
    by = join_by("Postcode")
  )

loc_shape <- sf::st_as_sf(get_points_shape(data)) %>%
  select(Category, Name, Postcode)

brum_shape <- sf::st_as_sf(Constituency) %>%
  filter(Area == "Birmingham") 

credits <- paste0("Contains OS data \u00A9 Crown copyright and database right ",
                  # Get current year
                  format(Sys.Date(), "%Y"),
                  ". Source:\nOffice for National Statistics licensed under the Open Government Licence v.3.0."
)

staic_map <- tm_shape(brum_shape) +
  tm_text("Cnsttnc", size = 0.8, col = "darkgrey") +
  tm_borders(lwd = 1, col = "darkgrey") +
  #tm_basemap("CartoDB.Positron") +
  tm_shape(loc_shape) +
  tm_dots(
    fill = "Category",
    col = NA,
    lwd = 0,
    size = 0.5,
    fill.legend = tm_legend(
      title = "Hub Category"
    )
  ) +
  tm_credits(
    credits,
    size = 0.6,
    position = c("LEFT", "BOTTOM")
  ) +
  tm_layout(
    legend.position = c("LEFT", "TOP"),
    scale = 0.8,
    inner.margins = c(0.08, 0.2, 0.08, 0.08),
    frame = FALSE,
    legend.frame.alpha = 0,
    legend.frame.lwd = 0,
    legend.bg.alpha = 0.4
    ) +
  tm_compass(
    type = "8star",
    size = 4,
    position = c("right", "bottom"),
    color.light = "white"
  )
staic_map

save_map(staic_map, "output/static-hub-map.png")


interactive_map <- tm_shape(brum_shape) +
  tm_text("Cnsttnc", size = 0.8, col = "darkgrey") +
  tm_borders(lwd = 1, col = "darkgrey") +
  tm_basemap("CartoDB.Positron") +
  tm_shape(loc_shape) +
  tm_dots(
    fill = "Category",
    col = NA,
    lwd = 0,
    size = 1.5,
    fill.legend = tm_legend(
      title = "Hub Category",
      
    ),
    fill.alpha = 0.6
  ) +
  tm_credits(
    credits,
    size = 1,
    position = c("LEFT", "BOTTOM")
  ) +
  tm_layout(
    legend.position = c("LEFT", "TOP"),
    scale = 0.8,
    frame = FALSE,
    legend.frame.alpha = 0,
    legend.frame.lwd = 0,
    legend.bg.alpha = 0.8
  ) +
  tm_compass(
    type = "8star",
    size = 4,
    position = c("right", "bottom"),
    color.light = "white"
  )
interactive_map

save_map(interactive_map, "output/interactive-hub-map.html")