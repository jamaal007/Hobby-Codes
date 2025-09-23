install.packages("sf")
install.packages("spatstat")
install.packages("maptools")




# Load required libraries
library(readxl)     # For reading Excel files
library(ggplot2)    # For creating visualizations
library(leaflet)    # For interactive maps
library(dplyr)      # For data manipulation
library(spatstat)   # For spatial point pattern analysis

# Read tree data from Excel file
# Replace 'tree_data.xlsx' with your actual Excel file path
trees_data <- read_excel("tree data.xlsx")

# Validate required columns
required_columns <- c("tree_id", "species", "latitude", "longitude", "dbh_cm")
if (!all(required_columns %in% colnames(trees_data))) {
  stop("Excel file must contain columns: ", paste(required_columns, collapse = ", "))
}

# Function to estimate tree height using an allometric equation
estimate_height <- function(dbh_cm, species) {
  params <- list(
    "Oak" = list(a = 0.5, b = 0.7),
    "Pine" = list(a = 0.4, b = 0.65),
    "Maple" = list(a = 0.45, b = 0.68),
    "Birch" = list(a = 0.48, b = 0.72)
  )
  default_params <- list(a = 0.45, b = 0.7)
  
  if (species %in% names(params)) {
    a <- params[[species]]$a
    b <- params[[species]]$b
  } else {
    a <- default_params$a
    b <- default_params$b
  }
  
  height <- a * dbh_cm^b
  return(height)
}

# Add estimated height to the dataset
trees_data <- trees_data %>%
  mutate(height_m = mapply(estimate_height, dbh_cm, species))

# Create a point pattern object for spatstat analysis
x <- trees_data$longitude
y <- trees_data$latitude
window <- owin(xrange = range(x), yrange = range(y))
ppp_trees <- ppp(x, y, window = window, marks = data.frame(species = trees_data$species, height_m = trees_data$height_m))

# 1. Kernel Density Map
# Use a small sigma for lat/lon scale (degrees)
density_map <- density(ppp_trees, sigma = 0.001)
density_im <- as.im(density_map)  # Convert to image for plotting
density_df <- as.data.frame(density_im)

# Plot kernel density map
density_plot <- ggplot() +
  geom_raster(data = density_df, aes(x = x, y = y, fill = value)) +
  scale_fill_gradientn(colors = c("blue", "green", "yellow", "red"), name = "Density") +
  geom_point(data = trees_data, aes(x = longitude, y = latitude), color = "black", size = 1) +
  theme_minimal() +
  labs(title = "Kernel Density Map of Tree Distribution",
       x = "Longitude", y = "Latitude")

# 2. Interactive Leaflet Map with Clustering
leaflet_map <- leaflet(data = trees_data) %>%
  addTiles() %>%
  addCircleMarkers(
    lng = ~longitude,
    lat = ~latitude,
    color = ~case_when(
      species == "Oak" ~ "green",
      species == "Pine" ~ "blue",
      species == "Maple" ~ "red",
      species == "Birch" ~ "orange",
      TRUE ~ "gray"
    ),
    radius = ~height_m/2,
    popup = ~paste("Tree ID:", tree_id, "<br>",
                   "Species:", species, "<br>",
                   "DBH (cm):", round(dbh_cm, 2), "<br>",
                   "Height (m):", round(height_m, 2)),
    clusterOptions = markerClusterOptions()
  ) %>%
  addLegend(
    position = "bottomright",
    colors = c("green", "blue", "red", "orange", "gray"),
    labels = c("Oak", "Pine", "Maple", "Birch", "Other"),
    title = "Species"
  )

# 3. Point Pattern Analysis: Nearest Neighbor Distance
g_function <- Gest(ppp_trees, correction = "none")  # No correction for small area

# Plot G-function
g_plot <- ggplot(data.frame(r = g_function$r, G = g_function$km), aes(x = r, y = G)) +
  geom_line(color = "blue") +
  geom_line(aes(y = g_function$theo), linetype = "dashed", color = "black") +
  theme_minimal() +
  labs(title = "Nearest Neighbor Distance (G-function)",
       x = "Distance (degrees)",
       y = "Cumulative Probability",
       caption = "Solid: Observed, Dashed: Expected under CSR")

# Function to save visualizations
save_visualizations <- function() {
  ggsave("tree_density_map.png", density_plot, width = 8, height = 6)
  ggsave("g_function_plot.png", g_plot, width = 8, height = 6)
  htmlwidgets::saveWidget(leaflet_map, "tree_spatial_map.html")
}

# Call the function to save visualizations
save_visualizations()

# Print summary statistics and spatial metrics
summary_stats <- trees_data %>%
  group_by(species) %>%
  summarise(
    count = n(),
    avg_height_m = mean(height_m, na.rm = TRUE),
    min_height_m = min(height_m, na.rm = TRUE),
    max_height_m = max(height_m, na.rm = TRUE),
    avg_dbh_cm = mean(dbh_cm, na.rm = TRUE)
  )

nn_dist <- mean(nndist(ppp_trees))
cat("Summary Statistics by Species:\n")
print(summary_stats)
cat("\nMean Nearest Neighbor Distance (degrees):", nn_dist, "\n")