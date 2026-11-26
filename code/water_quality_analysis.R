# GREAT SANDY STRAIT WATER QUALITY ANALYSIS
# Assessing coastal water quality against Queensland environmental objectives
# =====================================================

# Load required packages
library(tidyverse)
library(readxl)
library(lubridate)
library(sf)
library(cowplot)
library(maps)

# -----------------------------------------------------
# 1. IMPORT DATA
# -----------------------------------------------------

# Specify column types
column_types <- rep("guess", 30)

# Preserve laboratory data qualifiers as text
column_types[c(14, 17, 19, 21, 23, 25, 27, 29)] <- "text"

# Import water quality dataset
raw_data <- read_excel(
  "data/GreatSandyStraits_HerveyBay.xlsx",
  col_types = column_types,
  guess_max = 20000
)

dim(raw_data)
glimpse(raw_data)

# -----------------------------------------------------
# 2. EXPLORE DATA
# -----------------------------------------------------

# Count observations at each monitoring location
raw_data %>%
  count(SITENAME, sort = TRUE)

# Identify the date range and number of sampling years
raw_data %>%
  summarise(
    first_sample = min(DATETIME, na.rm = TRUE),
    last_sample = max(DATETIME, na.rm = TRUE),
    number_of_years = n_distinct(year(DATETIME))
  )

# Count observations by year
raw_data %>%
  mutate(year = year(DATETIME)) %>%
  count(year)

# Check measurement availability at each depth
raw_data %>%
  group_by(Depth_m) %>%
  summarise(
    total_records = n(),
    turbidity_records = sum(
      !is.na(`Turbidity (NTU)`)
    ),
    chlorophyll_records = sum(
      !is.na(`Chlorophyll-a (ug/L)`)
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(chlorophyll_records)) %>%
  print(n = 15)

# -----------------------------------------------------
# 3. CREATE NEAR-SURFACE DATASET
# -----------------------------------------------------

surface_data <- raw_data %>%
  mutate(
    date = as.Date(DATETIME),
    year = year(DATETIME)
  ) %>%
  filter(
    Depth_m == 0.2,
    year >= 2014,
    year <= 2025
  ) %>%
  select(
    site = SITENAME,
    site_code = SITECODE,
    date,
    year,
    depth = Depth_m,
    latitude = LATGDA94,
    longitude = LONGGDA94,
    turbidity = `Turbidity (NTU)`,
    salinity = `Salinity (PSU)`,
    chlorophyll = `Chlorophyll-a (ug/L)`,
    chl_qualifier =
      `Data qualifier for Chlorophyll-a (ug/L)`
  )

glimpse(surface_data)
dim(surface_data)
surface_data %>%
  count(year)

# -----------------------------------------------------
# 4. ASSESS MONITORING CONSISTENCY
# -----------------------------------------------------

# Count sampling visits for each site and year
site_coverage <- surface_data %>%
  distinct(site, date, year) %>%
  count(site, year, name = "visits") %>%
  pivot_wider(
    names_from = year,
    values_from = visits,
    values_fill = 0
  )

print(site_coverage, n = Inf, width = Inf)

# -----------------------------------------------------
# 5. ASSESS DATA COMPLETENESS
# -----------------------------------------------------

# Check the availability of each water quality indicator
data_completeness <- surface_data %>%
  group_by(site) %>%
  summarise(
    total_records = n(),
    turbidity_available = sum(!is.na(turbidity)),
    chlorophyll_available = sum(!is.na(chlorophyll)),
    chlorophyll_below_detection = sum(
      chl_qualifier == "<",
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    chlorophyll_completeness =
      round(chlorophyll_available / total_records * 100, 1)
  )

print(data_completeness, n = Inf, width = Inf)

# Identify the values associated with below-detection chlorophyll-a measurements

surface_data %>%
  filter(chl_qualifier == "<") %>%
  count(chlorophyll, sort = TRUE)

# Apply half the reporting limit (0.05 ug/L)
# to chlorophyll measurements flagged as <0.1 (LOR)

surface_data <- surface_data %>%
  mutate(
    chlorophyll_analysis = if_else(
      chl_qualifier %in% "<",
      0.05,
      chlorophyll
    )
  )

# Check the adjusted observations
surface_data %>%
  filter(chl_qualifier == "<") %>%
  select(
    site,
    date,
    chlorophyll,
    chl_qualifier,
    chlorophyll_analysis
  ) %>%
  print(n = 20)

surface_data %>%
  summarise(
    total_records = n(),
    adjusted_records = sum(chl_qualifier %in% "<"),
    missing_chlorophyll = sum(
      is.na(chlorophyll_analysis)
    )
  )

# -----------------------------------------------------
# 6. PREPARE SITE NAMES FOR VISUALISATION
# -----------------------------------------------------

surface_data <- surface_data %>%
  mutate(
    site_short = case_when(
      str_detect(site, "000003") ~ "GSS 000003",
      str_detect(site, "Boonooroo") ~ "Boonooroo",
      str_detect(site, "Boonlye Point") ~ "Boonlye Point",
      str_detect(site, "Stewart Island") ~ "Stewart Island",
      str_detect(site, "yellow beacon") ~ "Yellow Beacon",
      str_detect(site, "Tinnanba") ~ "Tinnanba",
      str_detect(site, "Ungowa Jetty") ~ "Ungowa Jetty",
      str_detect(site, "Urangan jetty") ~ "Urangan (Hervey Bay)",
      TRUE ~ site
    )
  )

unique(surface_data$site_short)

# -----------------------------------------------------
# 7. SUMMARISE CHLOROPHYLL BY SITE
# -----------------------------------------------------

chlorophyll_summary <- surface_data %>%
  group_by(site_short) %>%
  summarise(
    n = sum(!is.na(chlorophyll_analysis)),
    median_chla = median(
      chlorophyll_analysis,
      na.rm = TRUE
    ),
    q25 = quantile(
      chlorophyll_analysis,
      0.25,
      na.rm = TRUE
    ),
    q75 = quantile(
      chlorophyll_analysis,
      0.75,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(median_chla))

print(chlorophyll_summary, n = Inf)

# -----------------------------------------------------
# 8. VISUALISE CHLOROPHYLL BY SITE
# -----------------------------------------------------

# Prepare shorter labels for the figure
plot_data <- chlorophyll_summary %>%
  mutate(
    site_display = recode(
      site_short,
      "Urangan (Hervey Bay)" = "Urangan Jetty"
    )
  )

# Create the figure
chlorophyll_plot <- ggplot(
  plot_data,
  aes(y = reorder(site_display, median_chla))
) +
  
  # Interquartile ranges
  geom_segment(
    aes(
      x = q25,
      xend = q75,
      yend = reorder(site_display, median_chla)
    ),
    colour = "#83B8BD",
    linewidth = 1,
    lineend = "round"
  ) +
  
  # Median concentrations
  geom_point(
    aes(x = median_chla),
    colour = "#173F50",
    size = 3
  ) +
  
  # Axis formatting
  scale_x_continuous(
    limits = c(0, 2.5),
    breaks = seq(0, 2.5, 0.5),
    expand = expansion(mult = c(0, 0))
  ) +
  
  # Titles and labels
  labs(
    title = "Chlorophyll-a by monitoring site",
    subtitle = "Near-surface waters (0.2 m) | 2014–2025",
    x = "Chlorophyll-a concentration (µg/L)",
    y = NULL,
    caption = paste0(
      "Great Sandy Strait and Hervey Bay - ",
      "Queensland Government monitoring data\n",
      "Points: median; Lines: interquartile range"
    )
  ) +
  
  # Clean professional theme
  theme_minimal(base_size = 12) +
  
  theme(
    # Gridlines
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      colour = "#E6EAED",
      linewidth = 0.4
    ),
    
    # Title
    plot.title.position = "plot",
    plot.title = element_text(
      size = 17,
      face = "bold",
      colour = "#173F50",
      margin = margin(b = 7)
    ),
    
    # Subtitle
    plot.subtitle = element_text(
      size = 11,
      colour = "#596B73",
      margin = margin(b = 18)
    ),
    
    # Axis labels
    axis.text.y = element_text(
      size = 9,
      colour = "#33434A"
    ),
    axis.text.x = element_text(
      size = 10,
      colour = "#596B73"
    ),
    axis.title.x = element_text(
      size = 11,
      colour = "#33434A",
      margin = margin(t = 12)
    ),
    
    # Caption
    plot.caption.position = "plot",
    plot.caption = element_text(
      size = 9,
      colour = "#66777D",
      hjust = 0,
      lineheight = 1.4,
      margin = margin(t = 18)
    ),
    
    # Spacing around figure
    plot.margin = margin(20, 25, 20, 20)
  )

chlorophyll_plot

ggsave(
  filename = "outputs/figures/chlorophyll_spatial.png",
  plot = chlorophyll_plot,
  width = 11,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 9. ANALYSE TEMPORAL CHLOROPHYLL VARIATION
# -----------------------------------------------------

# Calculate annual median chlorophyll-a at each site

annual_chla <- surface_data %>%
  filter(!is.na(chlorophyll_analysis)) %>%
  group_by(site_short, year) %>%
  summarise(
    n_samples = n(),
    median_chla = median(chlorophyll_analysis),
    q25 = quantile(chlorophyll_analysis, 0.25),
    q75 = quantile(chlorophyll_analysis, 0.75),
    .groups = "drop"
  )

# Inspect the annual results for Tinnanba
annual_chla %>%
  filter(site_short == "Tinnanba") %>%
  arrange(year) %>%
  print(n = Inf)

# Check the number of samples contributing to annual site-level summaries

annual_chla %>%
  group_by(year) %>%
  summarise(
    sites = n_distinct(site_short),
    minimum_samples = min(n_samples),
    maximum_samples = max(n_samples),
    .groups = "drop"
  )

# -----------------------------------------------------
# 10. VISUALISE ANNUAL CHLOROPHYLL PATTERNS
# -----------------------------------------------------

# Prepare data for heatmap
heatmap_data <- annual_chla %>%
  mutate(
    site_short = factor(
      site_short,
      levels = rev(chlorophyll_summary$site_short)
    )
  )

# Create heatmap
chlorophyll_heatmap <- ggplot(
  heatmap_data,
  aes(
    x = factor(year),
    y = site_short,
    fill = median_chla
  )
) +
  
  # Draw heatmap tiles
  geom_tile(
    colour = "white",
    linewidth = 0.8
  ) +
  
  # Colour scale
  scale_fill_gradient(
    low = "#E5F2F0",
    high = "#174C60",
    name = "Chlorophyll-a\n(µg/L)"
  ) +
  
  # Titles and labels
  labs(
    title = "Annual patterns in chlorophyll-a",
    subtitle = "Great Sandy Strait and Hervey Bay | 2014–2025",
    x = "Year",
    y = NULL,
    caption = paste(
      "Annual median concentrations at 0.2 m depth. Sampling frequency was reduced in 2020–2021.",
      "\nSource: Queensland Government monitoring data."
    )
  ) +
  
  # Professional styling
  theme_minimal(base_size = 12) +
  
  theme(
    panel.grid = element_blank(),
    
    plot.title.position = "plot",
    
    plot.title = element_text(
      size = 17,
      face = "bold",
      colour = "#173F50"
    ),
    
    plot.subtitle = element_text(
      size = 11,
      colour = "#596B73",
      margin = margin(b = 18)
    ),
    
    axis.text.x = element_text(
      size = 10,
      colour = "#33434A"
    ),
    
    axis.text.y = element_text(
      size = 11,
      colour = "#33434A"
    ),
    
    axis.title.x = element_text(
      size = 11,
      margin = margin(t = 12)
    ),
    
    legend.title = element_text(
      size = 10,
      face = "bold"
    ),
    
    plot.caption.position = "plot",
    
    plot.caption = element_text(
      size = 9,
      colour = "#66777D",
      hjust = 0,
      lineheight = 1.4,
      margin = margin(t = 18)
    ),
    
    plot.margin = margin(20, 25, 20, 20)
  )

# Display figure
chlorophyll_heatmap


# Export annual chlorophyll heatmap
ggsave(
  filename = "outputs/figures/chlorophyll_heatmap.png",
  plot = chlorophyll_heatmap,
  width = 11,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 11. COMPARE CHLOROPHYLL-A WITH REFERENCE VALUES
# -----------------------------------------------------

chlorophyll_objectives <- surface_data %>%
  filter(!is.na(chlorophyll_analysis)) %>%
  group_by(site_short) %>%
  summarise(
    p20 = quantile(chlorophyll_analysis, 0.20),
    p50 = quantile(chlorophyll_analysis, 0.50),
    p80 = quantile(chlorophyll_analysis, 0.80),
    .groups = "drop"
  ) %>%
  arrange(desc(p50))

print(chlorophyll_objectives, n = Inf)

# Great Sandy Strait reference values for chlorophyll-a (GSS1)
reference_chla <- tibble(
  statistic = c("p20", "p50", "p80"),
  reference_value = c(0.6, 0.8, 1.3)
)

reference_chla

chlorophyll_objectives_long <- chlorophyll_objectives %>%
  pivot_longer(
    cols = c(p20, p50, p80),
    names_to = "statistic",
    values_to = "value"
  ) %>%
  mutate(
    statistic = factor(statistic, levels = c("p20", "p50", "p80"))
  )

# -----------------------------------------------------
# 12. CHECK MONITORING SITE COORDINATES
# -----------------------------------------------------

site_coordinates <- surface_data %>%
  group_by(site_short) %>%
  summarise(
    latitude = first(latitude),
    longitude = first(longitude),
    .groups = "drop"
  ) %>%
  arrange(desc(latitude))

# Display monitoring coordinates to 5 decimal places

site_coordinates %>%
  mutate(
    latitude = sprintf("%.5f", latitude),
    longitude = sprintf("%.5f", longitude)
  ) %>%
  print(n = Inf)


# -----------------------------------------------------
# 13. PREPARE MONITORING SITES FOR SPATIAL ANALYSIS
# -----------------------------------------------------

# Convert station coordinates into spatial points
site_points <- st_as_sf(
  site_coordinates,
  coords = c("longitude", "latitude"),
  crs = 4283,
  remove = FALSE
)

# Inspect the spatial dataset
print(site_points, n = Inf)

# Confirm the coordinate reference system
st_crs(site_points)$input

# -----------------------------------------------------
# 14. IMPORT OFFICIAL WATER QUALITY BOUNDARIES
# -----------------------------------------------------

# Queensland Government spatial data service
boundary_url <- paste0(
  "https://spatial-gis.information.qld.gov.au/",
  "arcgis/rest/services/Boundaries/",
  "AdminBoundariesFramework/FeatureServer/51/query",
  "?where=1%3D1",
  "&geometry=152.8%2C-25.8%2C153.2%2C-25.2",
  "&geometryType=esriGeometryEnvelope",
  "&inSR=4326",
  "&spatialRel=esriSpatialRelIntersects",
  "&outFields=water_type%2Cschedule%2Cenv_value_zone",
  "&returnGeometry=true",
  "&outSR=4326",
  "&f=geojson"
)

# Download spatial boundaries to project data folder
download.file(
  boundary_url,
  destfile = "data/water_types.geojson",
  mode = "wb"
)

# Import polygons and convert to GDA94
water_types <- st_read(
  "data/water_types.geojson",
  quiet = TRUE
) %>%
  st_transform(4283)

# Inspect the imported spatial dataset
glimpse(water_types)

# Identify available water classifications
water_types %>%
  st_drop_geometry() %>%
  distinct(
    water_type,
    schedule,
    env_value_zone
  ) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)


# -----------------------------------------------------
# 15. MATCH MONITORING SITES TO WATER TYPES
# -----------------------------------------------------

# Match each monitoring station with its corresponding water quality polygon
site_water_types <- st_join(
  site_points,
  water_types %>%
    select(water_type, schedule, env_value_zone),
  join = st_intersects,
  left = TRUE
)

# Display the matched classifications
site_water_types %>%
  st_drop_geometry() %>%
  select(site_short, water_type, schedule) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Check the number of matched rows
nrow(site_water_types)

# -----------------------------------------------------
# 16. CHECK ENVIRONMENTAL MANAGEMENT INTENT
# -----------------------------------------------------

# Adapt our previous boundary URL
management_url <- sub(
  "/51/query",
  "/50/query",
  boundary_url,
  fixed = TRUE
)

management_url <- sub(
  "water_type%2Cschedule%2Cenv_value_zone",
  "mi_type%2Cmi_id%2Cschedule",
  management_url,
  fixed = TRUE
)

# Download and import management intent polygons
download.file(
  management_url,
  "data/management_intent.geojson",
  mode = "wb"
)

management_intent <- st_read(
  "data/management_intent.geojson",
  quiet = TRUE
) %>%
  st_transform(4283)

# Match monitoring stations to management areas
site_management <- st_join(
  site_points,
  management_intent %>%
    select(mi_type, mi_id, schedule),
  join = st_intersects,
  left = TRUE
)

# Display results
site_management %>%
  st_drop_geometry() %>%
  select(site_short, mi_type, mi_id, schedule) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# -----------------------------------------------------
# 17. REFINED ENVIRONMENTAL OBJECTIVES FIGURE
# -----------------------------------------------------

# Reshape the observed percentiles for plotting
objective_data <- chlorophyll_objectives %>%
  pivot_longer(
    cols = c(p20, p50, p80),
    names_to = "percentile",
    values_to = "observed"
  ) %>%
  mutate(
    percentile = factor(
      percentile,
      levels = c("p20", "p50", "p80"),
      labels = c("20th percentile", "Median", "80th percentile")
    ),
    site_short = factor(
      site_short,
      levels = rev(chlorophyll_objectives$site_short)
    )
  )

# Prepare the GSS1 reference values
reference_data <- reference_chla %>%
  mutate(
    percentile = factor(
      statistic,
      levels = c("p20", "p50", "p80"),
      labels = c("20th percentile", "Median", "80th percentile")
    )
  )

# Create corrected figure
objective_plot <- ggplot(
  objective_data,
  aes(x = observed, y = site_short)
) +
  geom_vline(
    data = reference_data,
    aes(xintercept = reference_value),
    inherit.aes = FALSE,
    colour = "#C47754",
    linetype = "dashed",
    linewidth = 0.9
  ) +
  geom_point(
    colour = "#173F50",
    size = 3
  ) +
  facet_grid(
    percentile ~ .,
    scales = "free_x"
  ) +
  labs(
    title = "Chlorophyll-a and reference conditions",
    subtitle = "Eight GSS1 monitoring sites | 2014–2025",
    x = "Chlorophyll-a concentration (µg/L)",
    y = NULL,
    caption = paste0(
      "Points: observed site percentiles; Dashed lines: corresponding GSS1 reference values\n",
      "Source: Queensland Government monitoring data and ",
      "Great Sandy Strait water quality objectives"
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      colour = "#E6EAED"
    ),
    strip.text = element_text(
      face = "bold",
      colour = "#173F50",
      size = 11
    ),
    plot.title.position = "plot",
    plot.title = element_text(
      face = "bold",
      size = 17,
      colour = "#173F50"
    ),
    plot.subtitle = element_text(
      colour = "#596B73",
      size = 11,
      margin = margin(b = 15)
    ),
    axis.text = element_text(
      colour = "#33434A"
    ),
    plot.caption.position = "plot",
    plot.caption = element_text(
      size = 9,
      colour = "#66777D",
      hjust = 0,
      lineheight = 1.3
    ),
    plot.margin = margin(20, 25, 20, 20)
  )

objective_plot

# Export the corrected figure
ggsave(
  "outputs/figures/chlorophyll_objectives.png",
  plot = objective_plot,
  width = 11,
  height = 8,
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 18. ANALYSE TEMPORAL TURBIDITY VARIATION
# -----------------------------------------------------

# Calculate annual turbidity summaries for each site
annual_turbidity <- surface_data %>%
  group_by(site_short, year) %>%
  summarise(
    n_samples = sum(!is.na(turbidity)),
    median_turbidity = median(
      turbidity,
      na.rm = TRUE
    ),
    q25 = quantile(
      turbidity, 0.25, na.rm = TRUE
    ),
    q75 = quantile(
      turbidity, 0.75, na.rm = TRUE
    ),
    .groups = "drop"
  )

# Compare recent annual medians across all sites
annual_turbidity %>%
  filter(year >= 2018) %>%
  select(site_short, year, median_turbidity) %>%
  pivot_wider(
    names_from = year,
    values_from = median_turbidity
  ) %>%
  print(n = Inf, width = Inf)


# -----------------------------------------------------
# 19. VISUALISE ANNUAL TURBIDITY PATTERNS
# -----------------------------------------------------

# Prepare data for turbidity heatmap
turbidity_heatmap_data <- annual_turbidity %>%
  mutate(
    site_short = factor(
      site_short,
      levels = rev(chlorophyll_summary$site_short)
    )
  )

# Create turbidity heatmap
turbidity_heatmap <- ggplot(
  turbidity_heatmap_data,
  aes(
    x = factor(year),
    y = site_short,
    fill = median_turbidity
  )
) +
  
  geom_tile(
    colour = "white",
    linewidth = 0.8
  ) +
  
  scale_fill_gradient(
    low = "#E5F2F0",
    high = "#174C60",
    name = "Turbidity\n(NTU)"
  ) +
  
  labs(
    title = "Annual patterns in turbidity",
    subtitle = "Great Sandy Strait and Hervey Bay | 2014–2025",
    x = "Year",
    y = NULL,
    caption = paste0(
      "Annual median turbidity at 0.2 m depth. ",
      "Sampling frequency was reduced in 2020–2021.\n",
      "Source: Queensland Government water quality monitoring data."
    )
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    panel.grid = element_blank(),
    
    plot.title.position = "plot",
    
    plot.title = element_text(
      size = 17,
      face = "bold",
      colour = "#173F50"
    ),
    
    plot.subtitle = element_text(
      size = 11,
      colour = "#596B73",
      margin = margin(b = 18)
    ),
    
    axis.text.x = element_text(
      size = 10,
      colour = "#33434A"
    ),
    
    axis.text.y = element_text(
      size = 11,
      colour = "#33434A"
    ),
    
    axis.title.x = element_text(
      size = 11,
      margin = margin(t = 12)
    ),
    
    legend.title = element_text(
      size = 10,
      face = "bold"
    ),
    
    plot.caption.position = "plot",
    
    plot.caption = element_text(
      size = 9,
      colour = "#66777D",
      hjust = 0,
      lineheight = 1.4,
      margin = margin(t = 18)
    ),
    
    plot.margin = margin(20, 25, 20, 20)
  )

# Display figure
turbidity_heatmap

# Export turbidity heatmap
ggsave(
  filename = "outputs/figures/turbidity_heatmap.png",
  plot = turbidity_heatmap,
  width = 11,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

# -----------------------------------------------------
# 20. INVESTIGATE ADDITIONAL WATER QUALITY VARIABLES
# -----------------------------------------------------

# Check availability of salinity, nutrients and DO
additional_variables <- raw_data %>%
  filter(
    Depth_m == 0.2,
    between(year(DATETIME), 2014, 2025)
  ) %>%
  summarise(
    total_records = n(),
    
    salinity = sum(
      !is.na(`Salinity (PSU)`)
    ),
    
    total_nitrogen = sum(
      !is.na(`Total Nitrogen as N (mg/L)`)
    ),
    
    total_phosphorus = sum(
      !is.na(`Total Phosphorus as P (mg/L)`)
    ),
    
    dissolved_oxygen = sum(
      !is.na(`Dissolved Oxygen concentration (mg/L)`)
    ),
    
    nitrogen_qualified = sum(
      !is.na(`Data qualifier for Total Nitrogen as N (mg/L)`)
    ),
    
    phosphorus_qualified = sum(
      !is.na(`Data qualifier for Total Phosphorus as P (mg/L)`)
    )
  )

# Display results
print(additional_variables)

# -----------------------------------------------------
# 21. INVESTIGATE SALINITY AND FRESHWATER INFLUENCE
# -----------------------------------------------------

# Calculate annual near-surface salinity summaries
annual_salinity <- surface_data %>%
  group_by(site_short, year) %>%
  summarise(
    n_samples = sum(!is.na(salinity)),
    median_salinity = median(salinity, na.rm = TRUE),
    minimum_salinity = min(salinity, na.rm = TRUE),
    .groups = "drop"
  )

# Examine salinity surrounding the 2022 event
annual_salinity %>%
  filter(year %in% c(2019, 2021, 2022, 2023)) %>%
  mutate(
    median_salinity = round(median_salinity, 2),
    minimum_salinity = round(minimum_salinity, 2)
  ) %>%
  arrange(site_short, year) %>%
  print(n = Inf)

# -----------------------------------------------------
# 22. INVESTIGATE 2022 FRESHWATER INFLUENCE
# -----------------------------------------------------

# Find the lowest salinity observation at each monitoring site during 2022

lowest_salinity_2022 <- surface_data %>%
  filter(year == 2022) %>%
  group_by(site_short) %>%
  slice_min(
    order_by = salinity,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    site_short,
    date,
    salinity,
    turbidity,
    chlorophyll_analysis
  ) %>%
  arrange(salinity)

# Display the results
print(lowest_salinity_2022, n = Inf)

# Extract all observations from 2 March 2022
march_2022 <- surface_data %>%
  filter(date == as.Date("2022-03-02")) %>%
  select(
    site_short,
    date,
    salinity,
    turbidity,
    chlorophyll_analysis
  ) %>%
  arrange(salinity)

# Display all sites sampled on this date
print(march_2022, n = Inf)

# Check how many sites were sampled
n_distinct(march_2022$site_short)

# -----------------------------------------------------
# 23. INVESTIGATE THE 2022 FLOOD PERIOD
# -----------------------------------------------------

# Prepare three water quality indicators
event_data <- surface_data %>%
  filter(
    date >= as.Date("2021-01-01"),
    date <= as.Date("2023-12-31")
  ) %>%
  mutate(
    month = floor_date(date, "month")
  ) %>%
  select(
    site_short,
    month,
    salinity,
    turbidity,
    chlorophyll_analysis
  ) %>%
  pivot_longer(
    cols = c(
      salinity,
      turbidity,
      chlorophyll_analysis
    ),
    names_to = "indicator",
    values_to = "value",
    values_drop_na = TRUE
  ) %>%
  group_by(indicator, site_short, month) %>%
  summarise(
    value = median(value),
    .groups = "drop"
  ) %>%
  group_by(indicator, month) %>%
  summarise(
    median_value = median(value),
    q25 = quantile(value, 0.25),
    q75 = quantile(value, 0.75),
    n_sites = n_distinct(site_short),
    .groups = "drop"
  ) %>%
  mutate(
    indicator = factor(
      indicator,
      levels = c(
        "salinity",
        "turbidity",
        "chlorophyll_analysis"
      ),
      labels = c(
        "Salinity (PSU)",
        "Turbidity (NTU)",
        "Chlorophyll-a (µg/L)"
      )
    )
  )

event_data_plot <- event_data %>%
  group_by(indicator) %>%
  complete(
    month = seq.Date(
      as.Date("2021-01-01"),
      as.Date("2023-12-01"),
      by = "month"
    )
  ) %>%
  ungroup()

flood_plot <- ggplot(
  event_data_plot,
  aes(x = month, y = median_value)
) +
  
  # Highlight March 2022 sampling
  geom_vline(
    xintercept = as.Date("2022-03-01"),
    linetype = "dashed",
    colour = "#C47754",
    linewidth = 0.8
  ) +
  
  # Inter-site variability
  geom_ribbon(
    aes(ymin = q25, ymax = q75),
    fill = "#83B8BD",
    alpha = 0.3
  ) +
  
  # Monthly median
  geom_line(
    colour = "#173F50",
    linewidth = 1.1
  ) +
  
  geom_point(
    colour = "#173F50",
    size = 1.8
  ) +
  
  # Separate panels for each indicator
  facet_wrap(
    ~indicator,
    ncol = 1,
    scales = "free_y"
  ) +
  
  scale_x_date(
    date_breaks = "6 months",
    date_labels = "%b %Y"
  ) +
  
  labs(
    title = "Water quality around the 2022 flood period",
    subtitle = "Near-surface monitoring | Great Sandy Strait",
    x = NULL,
    y = NULL,
    caption = paste0(
      "Lines: monthly medians across stations; Shading: inter-site interquartile range; Dashed line: March 2022 sampling\n",
      "Source: Queensland Government"
    )
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      colour = "#EDF0F2"
    ),
    strip.text = element_text(
      face = "bold",
      size = 12,
      colour = "#173F50"
    ),
    plot.title.position = "plot",
    plot.title = element_text(
      face = "bold",
      size = 17,
      colour = "#173F50"
    ),
    plot.subtitle = element_text(
      colour = "#596B73",
      margin = margin(b = 15)
    ),
    plot.caption.position = "plot",
    plot.caption = element_text(
      size = 9,
      colour = "#66777D",
      hjust = 0,
      lineheight = 1.3
    ),
    plot.margin = margin(20, 25, 20, 20)
  )

flood_plot

# Export figure
ggsave(
  "outputs/figures/flood_water_quality.png",
  plot = flood_plot,
  width = 11,
  height = 8,
  dpi = 300,
  bg = "white"
)


# -----------------------------------------------------
# 24. MAP GREAT SANDY STRAIT MONITORING SITES
# -----------------------------------------------------

# Select relevant government water-type polygons
gss_area <- water_types %>%
  filter(
    schedule == "Great Sandy Strait and Coastal Creeks"
  )

# Create map
site_map <- ggplot() +
  
  # Mapped water areas
  geom_sf(
    data = gss_area,
    fill = "#DCEBEC",
    colour = "#A9C6C9",
    linewidth = 0.4
  ) +
  
  # Monitoring stations
  geom_sf(
    data = site_points,
    colour = "#173F50",
    size = 2.8
  ) +
  
  # Station labels
  geom_text(
    data = site_coordinates,
    aes(
      x = longitude,
      y = latitude,
      label = site_short
    ),
    hjust = 0,
    nudge_x = 0.025,
    size = 3.4,
    colour = "#173F50"
  ) +
  
  # Geographical extent without crowded axis labels
  coord_sf(
    xlim = c(152.80, 153.29),
    ylim = c(-25.82, -25.19),
    expand = FALSE,
    datum = NA
  ) +
  
  labs(
    title = "Great Sandy Strait monitoring sites",
    subtitle = "Eight near-surface stations | 2014–2025",
    caption = paste0(
      "Pale blue: mapped lower-estuary waters\n",
      "Source: Queensland Government spatial and monitoring data"
    )
  ) +
  
  theme_void(base_size = 12) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      colour = "#173F50",
      margin = margin(b = 7)
    ),
    plot.subtitle = element_text(
      size = 11,
      colour = "#596B73",
      margin = margin(b = 15)
    ),
    plot.caption = element_text(
      size = 9,
      colour = "#66777D",
      hjust = 0,
      lineheight = 1.3,
      margin = margin(t = 15)
    ),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(20, 20, 20, 20)
  )

site_map

# Export portrait version
ggsave(
  "outputs/figures/site_map.png",
  plot = site_map,
  width = 7.5,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Create locator inset map
study_bbox <- st_bbox(
  c(
    xmin = 152.80,
    xmax = 153.29,
    ymin = -25.82,
    ymax = -25.19
  ),
  crs = st_crs(site_points)
)

study_box_sf <- st_as_sfc(study_bbox)

# Australia outline for locator map
australia_map <- map_data(
  "world",
  region = "Australia"
)

# Queensland-focused locator map
inset_map <- ggplot() +
  
  geom_polygon(
    data = australia_map,
    aes(x = long, y = lat, group = group),
    fill = "#E8ECEC",
    colour = "#A7B5B9",
    linewidth = 0.3
  ) +
  
  # Approximate study-area box
  annotate(
    "rect",
    xmin = 152.80,
    xmax = 153.29,
    ymin = -25.82,
    ymax = -25.19,
    fill = NA,
    colour = "#C47754",
    linewidth = 1
  ) +
  
  # Location point
  annotate(
    "point",
    x = 153.03,
    y = -25.50,
    colour = "#C47754",
    size = 3
  ) +
  
  coord_quickmap(
    xlim = c(137, 154.5),
    ylim = c(-29.5, -9.5),
    expand = FALSE
  ) +
  
  labs(
    title = "Queensland"
  ) +
  
  theme_void(base_size = 10) +
  
  theme(
    plot.title = element_text(
      size = 10,
      face = "bold",
      colour = "#173F50",
      hjust = 0.5,
      margin = margin(b = 5)
    ),
    panel.background = element_rect(
      fill = "white",
      colour = "#BFC8CC",
      linewidth = 0.5
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

inset_map

site_map_with_inset <- ggdraw() +
  draw_plot(site_map) +
  draw_plot(
    inset_map,
    x = 0.63,
    y = 0.08,
    width = 0.28,
    height = 0.28
  )

site_map_with_inset

ggsave(
  "outputs/figures/site_map_inset.png",
  plot = site_map_with_inset,
  width = 7.5,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)
