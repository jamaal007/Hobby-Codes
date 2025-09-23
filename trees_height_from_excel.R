# Load required libraries
library(readxl)     # For reading Excel files
library(ggplot2)    # For creating visualizations
library(leaflet)    # For interactive maps
library(dplyr)      # For data manipulation

# Read tree data from Excel file
# Replace 'tree data.xlsx' with your actual Excel file path
trees_data <- read_excel("tree data.xlsx")

# Validate required columns
required_columns <- c("tree_id", "species", "latitude", "longitude", "dbh_cm")
if (!all(required_columns %in% colnames(trees_data))) {
  stop("Excel file must contain columns: ", paste(required_columns, collapse = ", "))
}

# Function to estimate tree height using an allometric equation
# Using a generic allometric model: Height (m) = a * DBH^b
# Parameters a and b are simplified averages; adjust based on species-specific models if available
estimate_height <- function(dbh_cm, species) {
  # Default parameters for different species (example values)
  params <- list(
    "Oak" = list(a = 0.5, b = 0.7),
    "Pine" = list(a = 0.4, b = 0.65),
    "Maple" = list(a = 0.45, b = 0.68),
    "Birch" = list(a = 0.48, b = 0.72)
  )
  
  # Default parameters for unknown species
  default_params <- list(a = 0.45, b = 0.7)
  
  # Select parameters based on species
  if (species %in% names(params)) {
    a <- params[[species]]$a
    b <- params[[species]]$b
  } else {
    a <- default_params$a
    b <- default_params$b
  }
  
  # Calculate height (in meters)
  height <- a * dbh_cm^b
  return(height)
}

# Add estimated height to the dataset
trees_data <- trees_data %>%
  mutate(height_m = mapply(estimate_height, dbh_cm, species))

# 1. Scatter Plot of Tree Heights
# Visualize tree heights by species and DBH
scatter_plot <- ggplot(trees_data, aes(x = dbh_cm, y = height_m, color = species)) +
  geom_point(alpha = 0.6, size = 3) +
  theme_minimal() +
  labs(title = "Tree Heights by Species and DBH",
       x = "Diameter at Breast Height (cm)",
       y = "Estimated Height (m)",
       color = "Species") +
  theme(legend.position = "right")

# 2. Interactive Leaflet Map
# Create an interactive map showing tree locations and heights
leaflet_map <- leaflet(data = trees_data) %>%
  addTiles() %>%  # Add default OpenStreetMap tiles
  addCircleMarkers(
    lng = ~longitude,
    lat = ~latitude,
    color = ~case_when(
      species == "Oak" ~ "green",
      species == "Pine" ~ "blue",
      species == "Maple" ~ "red",
      species == "Birch" ~ "orange",
      TRUE ~ "gray"  # Default color for other species
    ),
    radius = ~height_m/2,  # Scale marker size by height
    popup = ~paste("Tree ID:", tree_id, "<br>",
                   "Species:", species, "<br>",
                   "DBH (cm):", round(dbh_cm, 2), "<br>",
                   "Height (m):", round(height_m, 2))
  ) %>%
  addLegend(
    position = "bottomright",
    colors = c("green", "blue", "red", "orange", "gray"),
    labels = c("Oak", "Pine", "Maple", "Birch", "Other"),
    title = "Species"
  )

# Function to save visualizations
save_visualizations <- function() {
  # Save scatter plot
  ggsave("tree_height_scatter.png", scatter_plot, width = 8, height = 6)
  
  # Save leaflet map as HTML
  htmlwidgets::saveWidget(leaflet_map, "tree_height_map.html")
}

# Call the function to save visualizations
save_visualizations()

# Print summary statistics of tree heights by species
summary_stats <- trees_data %>%
  group_by(species) %>%
  summarise(
    count = n(),
    avg_height_m = mean(height_m, na.rm = TRUE),
    min_height_m = min(height_m, na.rm = TRUE),
    max_height_m = max(height_m, na.rm = TRUE),
    avg_dbh_cm = mean(dbh_cm, na.rm = TRUE)
  )

# Print the summary
print(summary_stats)