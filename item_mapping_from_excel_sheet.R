# Load required libraries
library(readxl)     # For reading Excel files
library(ggplot2)    # For creating visualizations
library(leaflet)    # For interactive maps
library(dplyr)      # For data manipulation

# Read data from Excel file
# Replace 'items_data.xlsx' with your actual Excel file path
items_data <- read_excel("items details.xlsx")

# Validate required columns
required_columns <- c("item_id", "item_type", "latitude", "longitude", "value", "category")
if (!all(required_columns %in% colnames(items_data))) {
  stop("Excel file must contain columns: ", paste(required_columns, collapse = ", "))
}

# 1. Scatter Plot Mapping
# Create a scatter plot to visualize items by type and value
scatter_plot <- ggplot(items_data, aes(x = longitude, y = latitude, 
                                       color = item_type, size = value)) +
  geom_point(alpha = 0.6) +
  scale_size(range = c(2, 10)) +
  theme_minimal() +
  labs(title = "Items Distribution by Type and Value",
       x = "Longitude",
       y = "Latitude",
       color = "Item Type",
       size = "Value") +
  theme(legend.position = "right")

# 2. Interactive Leaflet Map
# Create an interactive map showing item locations
leaflet_map <- leaflet(data = items_data) %>%
  addTiles() %>%  # Add default OpenStreetMap tiles
  addCircleMarkers(
    lng = ~longitude,
    lat = ~latitude,
    color = ~case_when(
      item_type == "Electronics" ~ "blue",
      item_type == "Clothing" ~ "red",
      item_type == "Books" ~ "green",
      item_type == "Food" ~ "orange",
      TRUE ~ "gray"  # Default color for unexpected item_type values
    ),
    radius = ~value/100,  # Scale marker size by value
    popup = ~paste("Item ID:", item_id, "<br>",
                   "Type:", item_type, "<br>",
                   "Value:", round(value, 2))
  ) %>%
  addLegend(
    position = "bottomright",
    colors = c("blue", "red", "green", "orange"),
    labels = c("Electronics", "Clothing", "Books", "Food"),
    title = "Item Type"
  )

# 3. Faceted Plot by Category
# Create separate plots for each category
faceted_plot <- ggplot(items_data, aes(x = longitude, y = latitude, 
                                       color = item_type)) +
  geom_point(aes(size = value), alpha = 0.6) +
  facet_wrap(~category) +
  theme_minimal() +
  labs(title = "Item Distribution by Category",
       x = "Longitude",
       y = "Latitude",
       color = "Item Type",
       size = "Value")

# Function to save plots
save_visualizations <- function() {
  # Save scatter plot
  ggsave("scatter_map_plot.png", scatter_plot, width = 8, height = 6)
  
  # Save faceted plot
  ggsave("faceted_map_plot.png", faceted_plot, width = 10, height = 8)
  
  # Save leaflet map as HTML
  htmlwidgets::saveWidget(leaflet_map, "item_on_map.html")
}

# Call the function to save visualizations
save_visualizations()

# Print summary statistics
summary_stats <- items_data %>%
  group_by(item_type) %>%
  summarise(
    count = n(),
    avg_value = mean(value),
    min_value = min(value),
    max_value = max(value)
  )

# Print the summary
print(summary_stats)