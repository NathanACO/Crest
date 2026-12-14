library(elevatr)
library(terra)
library(sf)
library(marmap)
library(giscoR)
library(conflicted)
library(tidyverse)
library(readxl)
library(viridis)

country_sf <- giscoR::gisco_get_countries(year = "2016",epsg = "4326", resolution = "20", country = "France")
country_transformed <- st_transform(country_sf)
country_elevation <- get_elev_raster(locations = country_transformed, z = 8, clip = "locations", override_size_check = TRUE)
country_elevation_df <- as.data.frame(country_elevation, xy = T) %>% na.omit()
colnames(country_elevation_df)[3] <- "elevation"
#Pollen_Database_Stat <- read_excel("Subset_Neo_Pollen_DB.xlsx", sheet = "Metadata")
#country_map2 <- ggplot() + geom_tile(data = country_elevation_df,aes(x = x, y = y, fill = elevation)) + xlim(-5,10) + ylim(40,55) + scale_fill_etopo() + coord_sf() + theme_minimal() + theme(text = element_text(family = "France", color = "#22211d"), axis.line = element_blank(),axis.text.x = element_blank(),axis.text.y = element_blank(),axis.ticks = element_blank(),axis.title.x = element_blank(),axis.title.y = element_blank(),legend.position = "none",panel.grid.major = element_line(color = "white", size = 0.2),panel.grid.minor = element_blank(),plot.title = element_text(size=18, color="grey20", hjust=1, vjust=-5),plot.caption = element_text(size=8, color="grey70", hjust=.15, vjust=20),plot.margin = unit(c(t=0, r=0, b=0, l=0),"lines"),plot.background = element_rect(fill = "white", color = NA), panel.background = element_rect(fill = "white", color = NA),panel.border = element_blank()) +labs(x = "", y = NULL, title = "Topographic map of France")

conflicts_prefer(dplyr::filter)
# Filter elevation data to only include 0 to 500m
#country_elevation_df <- country_elevation_df %>% filter(elevation >= 0 & elevation <= 500)

# Load Pollen Database metadata
Pollen_Database_Stat <- read_excel("Subset_Neo_Pollen_DB.xlsx", sheet = "Metadata")

# Create the original etopo2 color palette
etopo_cols <- rev(etopo.colors(8))

# Adjusting the colors: ensuring transition from blue (<= 0) to green (> 0)
custom_colors <- c(etopo_cols[1], etopo_cols[2], etopo_cols[3], etopo_cols[4:8])  # Custom palette preserving etopo2 but making sure elevation >0 transitions correctly
custom_values <- scales::rescale(c(-100, 0, 1, 500, 1000, 1500, 2500, 3500), to = c(0, 1))  # Rescale values to match the color transition points

# Define a more subtle color palette for the subregions
subregion_colors <- RColorBrewer::brewer.pal(n = length(unique(Pollen_Database_Stat$Subregion)), name = "Set2") # Using 'Set3' which is less contrasting

# Assign distinct shapes to each subregion (up to 6 subregions)
subregion_shapes <- c(16, 17, 15, 18, 13, 8)  # You can customize these as per your data needs

# Create the plot using the adjusted color and shape schemes
country_map <- ggplot() + 
  geom_tile(data = country_elevation_df, aes(x = x, y = y, fill = elevation)) +
  coord_sf(xlim = c(-5, 10), ylim = c(40, 53), expand = FALSE) + 
  scale_fill_gradientn(colors = custom_colors, 
                       values = custom_values, 
                       limits = c(-100, 3500), 
                       breaks = seq(0, 3500, by = 500),
                       name = "Elevation (m)") +
geom_point(data = Pollen_Database_Stat, 
             aes(x = Pollen_Database_Stat$`Longitude W`, y = Pollen_Database_Stat$`Latitude N`, 
                 group = Pollen_Database_Stat$Subregion, 
                 color = Pollen_Database_Stat$Subregion, 
                 shape = Pollen_Database_Stat$Subregion), 
             size = 2, alpha = 0.7) +
  scale_color_manual(values = subregion_colors) +   # Use the custom-defined color palette
  scale_shape_manual(values = subregion_shapes) +   # Assign distinct shapes for each subregion
  labs(title = "Map of France with sites", x = "Longitude", y = "Latitude", color = 'Subregions', shape = 'Subregions') +
  # Customize appearance
  theme_minimal() + 
  theme(
    text = element_text(family = "Arial", color = "#22211d"),  
    axis.line = element_line(color = "black"),  
    axis.text = element_text(size = 10, color = "black"), 
    axis.ticks = element_line(color = "black"),  
    legend.position = "right",
    #panel.grid.major = element_line(color = "grey80", size = 0.5),  # Grid lines for the background
    #panel.grid.minor = element_line(color = "grey90", size = 0.2),
    plot.title = element_text(size = 18, color = "grey20", hjust = 0.5, vjust = -1),
    plot.caption = element_text(size = 8, color = "grey70", hjust = .15, vjust = 20),
    plot.background = element_rect(fill = "white", color = NA), 
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_blank()
  )  
jpeg("Map_topo_France_sites.jpg", width = 2000, height = 1500, res = 300)
print(country_map)
ggsave(filename="Map_topo_France_sites.png", width=7, height=8.5, dpi = 600, device='png', country_map)


country_map2 <- ggplot() + 
  geom_tile(data = country_elevation_df, aes(x = x, y = y, fill = elevation)) +
  coord_sf(xlim = c(-5, 0.5), ylim = c(46, 50), expand = FALSE) + 
  scale_fill_gradientn(colors = custom_colors, 
                       values = custom_values, 
                       limits = c(-100, 3500), 
                       breaks = seq(0, 3500, by = 500),
                       name = "Elevation (m)") +
geom_point(data = Pollen_Database_Stat, 
             aes(x = Pollen_Database_Stat$`Longitude W`, y = Pollen_Database_Stat$`Latitude N`, 
                 group = Pollen_Database_Stat$Subregion, 
                 color = Pollen_Database_Stat$Subregion, 
                 shape = Pollen_Database_Stat$Subregion), 
             size = 2, alpha = 0.7) +
  scale_color_manual(values = subregion_colors) +   # Use the custom-defined color palette
  scale_shape_manual(values = subregion_shapes) +   # Assign distinct shapes for each subregion
  labs(title = "Map of France with sites", x = "Longitude", y = "Latitude", color = 'Subregions', shape = 'Subregions') +
  # Customize appearance
  theme_minimal() + 
  theme(
    text = element_text(family = "Arial", color = "#22211d"),  
    axis.line = element_line(color = "black"),  
    axis.text = element_text(size = 10, color = "black"), 
    axis.ticks = element_line(color = "black"),  
    legend.position = "right",
    panel.grid.major = element_line(color = "grey80", size = 0.5),  # Grid lines for the background
    panel.grid.minor = element_line(color = "grey90", size = 0.2),
    plot.title = element_text(size = 18, color = "grey20", hjust = 0.5, vjust = -1),
    plot.caption = element_text(size = 8, color = "grey70", hjust = .15, vjust = 20),
    plot.background = element_rect(fill = "white", color = NA), 
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_blank()
  )  
jpeg("Mapt_topo_sites_AM.jpg", width = 2000, height = 1500, res = 300)
print(country_map2)

country_map3 <- ggplot() + 
  geom_tile(data = country_elevation_df, aes(x = x, y = y, fill = elevation)) +
  coord_sf(xlim = c(-5, 10), ylim = c(40, 53), expand = FALSE) + 
  scale_fill_gradientn(colors = custom_colors, 
                       values = custom_values, 
                       limits = c(-100, 3500), 
                       breaks = seq(0, 3500, by = 500),
                       name = "Elevation (m)")+
  labs(title = "Map of France with topo", x = "Longitude", y = "Latitude") +
  # Customize appearance
  theme_minimal() + 
  theme(
    text = element_text(family = "Arial", color = "#22211d"),  
    axis.line = element_line(color = "black"),  
    axis.text = element_text(size = 10, color = "black"), 
    axis.ticks = element_line(color = "black"),  
    legend.position = "right",
    panel.grid.major = element_line(color = "grey80", size = 0.5),  # Grid lines for the background
    panel.grid.minor = element_line(color = "grey90", size = 0.2),
    plot.title = element_text(size = 18, color = "grey20", hjust = 0.5, vjust = -1),
    plot.caption = element_text(size = 8, color = "grey70", hjust = .15, vjust = 20),
    plot.background = element_rect(fill = "white", color = NA), 
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_blank()
  )  
jpeg("Map_topo_France.jpg", width = 2000, height = 1500, res = 300)
print(country_map3)
