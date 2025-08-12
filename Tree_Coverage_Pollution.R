library(tidyverse)
library(sf)
library(tmap)
library(jsonlite)
library(tigris)
library(dplyr)
library(ggplot2)
library(tigris) 
library(readxl)
library(leaflet)
library(biscale)
library(cowplot)

setwd("C:\Users\tuu06289\Desktop\GEOVIS\Final Project")

# Load JSON data
tree_data <- fromJSON("most-forested-states-2024.json")

# Change column names
tree_data <- tree_data %>%
  rename(
    Percent_Forested = `MostForestedStates%OfLandForestedPerc`,
    Forested_Acres = MostForestedStatesForestedAcres,
    Trees_Per_Capita = MostForestedStatesTreesPerCapita
  )

# Convert data to a data frame
forest_df <- as.data.frame(tree_data)

# Get state boundaries
state_boundaries <- tigris::states(cb = TRUE, year = 2020) %>%
  st_as_sf() %>%
  filter(!STUSPS %in% c("AK", "HI", "PR"))  # Exclude Alaska, Hawaii, and Puerto Rico for simplicity

# Join data with spatial information
state_map <- state_boundaries %>%
  left_join(forest_df, by = c("NAME" = "state"))

# Plot choropleth map
tmap_mode("view")
tm_shape(state_map) +
  tm_polygons("Percent_Forested", 
              title = "% Land Forested", 
              palette = "Greens", 
              style = "quantile",
              popup.vars = c("State" = "NAME", "% Forested" = "Percent_Forested"),
              id = NULL) +  # Disable default ID
  tm_layout(title = "Tree Coverage by U.S. State")

### Adding CO2 data ###

file_path <- "table4.xlsx"
table4_data <- read_excel(file_path, sheet = "Table 4", skip = 4)

# Clean the data explicitly using dplyr::select
colnames(table4_data)[1] <- "State"  # Rename the first column as 'State'
table4_data <- table4_data %>% 
  dplyr::select(State, `2022`) %>%
  dplyr::rename(CO2_Emissions_2022 = `2022`)

# Drop rows with NA values in 'State' or 'CO2_Emissions_2022'
CO2_data <- table4_data %>% filter(!is.na(State) & !is.na(CO2_Emissions_2022))

# Join to tree data
co2_forest_joined <- state_map %>%
  left_join(CO2_data, by = c("NAME" = "State"))

co2_forest_joined <- bi_class(co2_forest_joined, x = CO2_Emissions_2022, y = Percent_Forested, style = "quantile", dim = 3) # dim = 3 means 3*3 classes

# Create the interactive leaflet map
leaflet(co2_forest_joined) %>%
  addTiles() %>%  # Add default OpenStreetMap tiles
  addPolygons(
    fillColor = ~colorQuantile("Greens", Percent_Forested)(Percent_Forested),  # Color by tree coverage
    color = "#BDBDC3",
    weight = 1,
    fillOpacity = 0.7,
    popup = ~paste(
      "<strong>State:</strong> ", NAME, "<br>",
      "<strong>Tree Coverage:</strong> ", Percent_Forested, "%<br>",
      "<strong>CO2 Emissions (Metric Tons):</strong> ", CO2_Emissions_2022
    ),
    highlightOptions = highlightOptions(
      weight = 5,
      color = "#666",
      fillOpacity = 0.7,
      bringToFront = TRUE
    )
  ) %>%
  addLegend(
    position = "bottomright", 
    pal = colorQuantile("Greens", co2_forest_joined$Percent_Forested, n = 5),
    values = ~Percent_Forested,
    title = "Tree Coverage (%)",
    opacity = 0.7
  ) %>%
  addLegend(
    position = "bottomleft", 
    pal = colorQuantile("Reds", co2_forest_joined$CO2_Emissions_2022, n = 5),
    values = ~CO2_Emissions_2022,
    title = "CO2 Emissions (Metric Tons)",
    opacity = 0.7
  )

#Adding widgets for variable layers

leaflet(co2_forest_joined) %>%
  addTiles() %>%  # Add default OpenStreetMap tiles
  # Layer for Tree Coverage
  addPolygons(
    fillColor = ~colorQuantile("Greens", Percent_Forested)(Percent_Forested),
    color = "#BDBDC3",
    weight = 1,
    fillOpacity = 0.7,
    popup = ~paste(
      "<strong>State:</strong> ", NAME, "<br>",
      "<strong>Tree Coverage:</strong> ", Percent_Forested, "%<br>",
      "<strong>CO2 Emissions (per capita):</strong> ", CO2_Emissions_2022
    ),
    highlightOptions = highlightOptions(
      weight = 5,
      color = "#666",
      fillOpacity = 0.7,
      bringToFront = TRUE
    ),
    group = "Tree Coverage"  # Group the tree coverage layer
  ) %>%
  # Layer for CO2 Emissions
  addPolygons(
    fillColor = ~colorQuantile("Reds", CO2_Emissions_2022)(CO2_Emissions_2022),
    color = "#BDBDC3",
    weight = 1,
    fillOpacity = 0.7,
    popup = ~paste(
      "<strong>State:</strong> ", NAME, "<br>",
      "<strong>CO2 Emissions (Metric Tons):</strong> ", CO2_Emissions_2022, "<br>",
      "<strong>Tree Coverage:</strong> ", Percent_Forested, "%"
    ),
    highlightOptions = highlightOptions(
      weight = 5,
      color = "#666",
      fillOpacity = 0.7,
      bringToFront = TRUE
    ),
    group = "CO2 Emissions"  # Group the CO2 emissions layer
  ) %>%
  # Add layer control to toggle between the two layers
  addLayersControl(
    overlayGroups = c("Tree Coverage", "CO2 Emissions"),
    options = layersControlOptions(collapsed = FALSE)
  ) %>%
  # Optional: Add Legends for both variables
  addLegend(
    position = "bottomright", 
    pal = colorQuantile("Greens", co2_forest_joined$Percent_Forested, n = 5),
    values = ~Percent_Forested,
    title = "Tree Coverage (%)",
    opacity = 0.7
  ) %>%
  addLegend(
    position = "bottomleft", 
    pal = colorQuantile("Reds", co2_forest_joined$CO2_Emissions_2022, n = 5),
    values = ~CO2_Emissions_2022, 
    title = "CO2 Emissions (Metric Tons)",
    opacity = 0.7,
    labFormat = labelFormat(transform = function(x) format(x, big.mark = ",", scientific = FALSE))  # Formats as plain numbers
  )

########

# Ensure the CO2_Emissions_2022 column is numeric
co2_forest_joined$CO2_Emissions_2022 <- as.numeric(co2_forest_joined$CO2_Emissions_2022)

# Define a color palette using colorBin for CO2 emissions
co2_palette <- colorBin("Reds", domain = co2_forest_joined$CO2_Emissions_2022, bins = 5)

# Leaflet map with updated legends
leaflet(co2_forest_joined) %>%
  addTiles() %>%  # Add default OpenStreetMap tiles
  
  # Layer for Tree Coverage
  addPolygons(
    fillColor = ~colorQuantile("Greens", Percent_Forested)(Percent_Forested),
    color = "#BDBDC3",
    weight = 1,
    fillOpacity = 0.7,
    popup = ~paste(
      "<strong>State:</strong> ", NAME, "<br>",
      "<strong>Tree Coverage:</strong> ", Percent_Forested, "%<br>",
      "<strong>CO2 Emissions (Metric Tons):</strong> ", CO2_Emissions_2022
    ),
    highlightOptions = highlightOptions(
      weight = 5,
      color = "#666",
      fillOpacity = 0.7,
      bringToFront = TRUE
    ),
    group = "Tree Coverage"  # Group the tree coverage layer
  ) %>%
  
  # Layer for CO2 Emissions
  addPolygons(
    fillColor = ~co2_palette(CO2_Emissions_2022),
    color = "#BDBDC3",
    weight = 1,
    fillOpacity = 0.7,
    popup = ~paste(
      "<strong>State:</strong> ", NAME, "<br>",
      "<strong>CO2 Emissions (Metric Tons):</strong> ", CO2_Emissions_2022, "<br>",
      "<strong>Tree Coverage:</strong> ", Percent_Forested, "%"
    ),
    highlightOptions = highlightOptions(
      weight = 5,
      color = "#666",
      fillOpacity = 0.7,
      bringToFront = TRUE
    ),
    group = "CO2 Emissions"  # Group the CO2 emissions layer
  ) %>%
  
  # Add layer control to toggle between the two layers
  addLayersControl(
    overlayGroups = c("Tree Coverage", "CO2 Emissions"),
    options = layersControlOptions(collapsed = FALSE)
  ) %>%
  
  # Add Legend for Tree Coverage
  addLegend(
    position = "bottomright", 
    pal = colorQuantile("Greens", co2_forest_joined$Percent_Forested, n = 5),
    values = ~Percent_Forested,
    title = "Tree Coverage (%)",
    opacity = 0.7
  ) %>%
  
  # Add Legend for CO2 Emissions
  addLegend(
    position = "bottomleft", 
    pal = co2_palette,
    values = co2_forest_joined$CO2_Emissions_2022, 
    title = "CO2 Emissions (Metric Tons)",
    opacity = 0.7,
    labFormat = labelFormat(
      transform = identity,  # Keeps values unchanged
      digits = 0,           # No decimal places
      big.mark = ","        # Adds commas for thousands
    )
  )
