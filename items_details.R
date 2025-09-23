# Load required libraries
library(ggplot2)    # For creating visualizations
library(leaflet)    # For interactive maps
library(dplyr)      # For data manipulation

# Create sample dataset
set.seed(123)  # For reproducibility
sample_data <- data.frame(
  item_id = 1:100,
  item_type = sample(c("Electronics", "Clothing", "Books", "Food"), 100, replace = TRUE),
  latitude = runif(100, 40.6, 40.8),    # Random coordinates in NYC area
  longitude = runif(100, -74.1, -73.9),
  value = runif(100, 10, 1000),         # Random values for items
  category = sample(c("A", "B", "C"), 100, replace = TRUE)
)

# 1. Scatter Plot Mapping
# Create a scatter plot to visualize items by type and value
scatter_plot <- ggplot(sample_data, aes(x = longitude, y = latitude, 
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
leaflet_map <- leaflet(data = sample_data) %>%
  addTiles() %>%  # Add default OpenStreetMap tiles
  addCircleMarkers(
    lng = ~longitude,
    lat = ~latitude,
    color = ~case_when(
      item_type == "Electronics" ~ "blue",
      item_type == "Clothing" ~ "red",
      item_type == "Books" ~ "green",
      item_type == "Food" ~ "orange"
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
faceted_plot <- ggplot(sample_data, aes(x = longitude, y = latitude, 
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
  ggsave("scatter_plot.png", scatter_plot, width = 8, height = 6)
  
  # Save faceted plot
  ggsave("faceted_plot.png", faceted_plot, width = 10, height = 8)
  
  # Save leaflet map as HTML
  htmlwidgets::saveWidget(leaflet_map, "item_map.html")
}

# Call the function to save visualizations
save_visualizations()

# Print summary statistics
summary_stats <- sample_data %>%
  group_by(item_type) %>%
  summarise(
    count = n(),
    avg_value = mean(value),
    min_value = min(value),
    max_value = max(value)
  )

# Print the summary
print(summary_stats)