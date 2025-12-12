#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
library(shiny)
library(sf)
library(tigris)
library(data.table)
library(dplyr)
library(tmap)
library(RColorBrewer)

options(tigris_use_cache = TRUE)

# ------------------------------
# LOAD SANTA FE COUNTY
# ------------------------------
nm_counties <- counties(state = "NM", year = 2020) %>% st_as_sf()
santa_fe <- nm_counties %>% filter(NAME == "Santa Fe") %>% st_transform(4326)

# ------------------------------
# LOAD GBIF CSV
# ------------------------------
occ_raw <- fread("C:/Users/webbl/OneDrive/Documents/Desktop/Final-Projects/data/0048013-251120083545085.csv", sep = "\t")

# Clean column names
names(occ_raw) <- trimws(names(occ_raw))
names(occ_raw) <- gsub("\\s+", "", names(occ_raw))
names(occ_raw) <- tolower(names(occ_raw))

# Ensure required columns exist
required_cols <- c("species", "decimallatitude", "decimallongitude", "eventdate")
missing_cols <- setdiff(required_cols, names(occ_raw))
if (length(missing_cols) > 0) stop("Missing columns: ", paste(missing_cols, collapse = ", "))

# Remove rows with missing coordinates
occ_raw <- occ_raw[!is.na(decimallatitude) & !is.na(decimallongitude)]

# Convert to sf
occ_sf_raw <- st_as_sf(
  occ_raw,
  coords = c("decimallongitude", "decimallatitude"),
  crs = 4326,
  remove = FALSE
)

# ------------------------------
# LIMIT OVERREPRESENTED SPECIES
# ------------------------------
set.seed(42)
occ_sf_small <- occ_sf_raw %>%
  group_by(species) %>%
  group_modify(~ {
    n_sample <- min(3000, nrow(.x))
    .x %>% slice_sample(n = n_sample)
  }) %>%
  ungroup()

# Convert back to sf
occ_sf_small <- st_as_sf(occ_sf_small, sf_column_name = attr(occ_sf_raw, "sf_column"))

# Extra safety
occ_sf_small <- occ_sf_small %>% filter(!is.na(decimallatitude) & !is.na(decimallongitude))

# ------------------------------
# EXTRACT YEAR FROM eventDate
# ------------------------------
occ_sf_small$year_numeric <- as.numeric(substr(occ_sf_small$eventdate, 1, 4))

# ------------------------------
# Identify species with at least one point in Santa Fe
# ------------------------------
species_in_sf <- occ_sf_small %>%
  filter(lengths(st_intersects(., santa_fe)) > 0) %>%
  pull(species) %>%
  unique()

# Extract all years available in filtered species
years_available <- sort(unique(occ_sf_small$year_numeric))

# ------------------------------
# UI
# ------------------------------
ui <- fluidPage(
  titlePanel("Santa Fe Hummingbird Occurrences"),
  
  sidebarLayout(
    sidebarPanel(
      # Checkbox group for multiple species
      checkboxGroupInput(
        "species",
        "Choose species to display:",
        choices = sort(species_in_sf),
        selected = sort(species_in_sf)[1]
      ),
      
      # Year slider
      sliderInput(
        "year",
        "Select year range:",
        min = min(years_available, na.rm = TRUE),
        max = max(years_available, na.rm = TRUE),
        value = c(min(years_available, na.rm = TRUE), max(years_available, na.rm = TRUE)),
        step = 1,
        sep = ""
      ),
      
      # Summary statistics
      h4("Summary Statistics"),
      verbatimTextOutput("summary_stats")
    ),
    
    mainPanel(
      tmapOutput("map", height = "700px")
    )
  )
)

# ------------------------------
# SERVER
# ------------------------------
server <- function(input, output, session) {
  
  occ_filtered <- reactive({
    req(input$species)
    req(input$year)
    
    selected <- occ_sf_small %>% 
      filter(
        species %in% input$species,
        year_numeric >= input$year[1],
        year_numeric <= input$year[2]
      )
    
    # Clip to Santa Fe
    intersects_logical <- lengths(st_intersects(selected, santa_fe)) > 0
    clipped <- selected[intersects_logical, ]
    
    # If no points, return NULL
    if (nrow(clipped) == 0) return(NULL)
    
    # Sample up to 500 points safely
    n_points <- min(500, nrow(clipped))
    clipped %>% slice_sample(n = n_points)
  })
  
  # Dynamic summary statistics
  output$summary_stats <- renderPrint({
    pts <- occ_filtered()
    
    if (is.null(pts) || nrow(pts) == 0) {
      "No data for selected species/year."
    } else {
      cat("Number of occurrences:", nrow(pts), "\n")
      cat("Number of species:", length(unique(pts$species)), "\n")
      cat("Years covered:", min(pts$year_numeric), "to", max(pts$year_numeric), "\n")
      cat("Species present:", paste(sort(unique(pts$species)), collapse = ", "))
    }
  })
  
  output$map <- renderTmap({
    tmap_mode("view")  # interactive map
    
    pts <- occ_filtered()
    
    if (is.null(pts) || nrow(pts) == 0) {
      tm_shape(santa_fe) +
        tm_polygons(col = "lightblue", alpha = 0.4, border.col = "black") +
        tm_layout(
          title = "No Data for selected species/year",
          legend.outside = TRUE
        )
    } else {
      species_unique <- sort(unique(pts$species))
      n_colors <- length(species_unique)
      palette_colors <- RColorBrewer::brewer.pal(min(9, n_colors), "Set1")
      if (n_colors > 9) palette_colors <- rep(palette_colors, length.out = n_colors)
      
      tm_shape(santa_fe) +
        tm_polygons(col = "lightblue", alpha = 0.4, border.col = "black") +
        tm_shape(pts) +
        tm_dots(
          col = "species",
          palette = palette_colors,
          size = 0.5,
          alpha = 0.8,
          popup.vars = c("Species" = "species", "Year" = "year_numeric")
        ) +
        tm_layout(
          title = "Hummingbird Occurrences in Santa Fe County",
          legend.outside = TRUE
        ) +
        tm_scale_bar(position = c("left", "bottom")) +
        tm_compass(type = "8star", position = c("right", "top"), size = 2)
    }
  })
}

# Run the app
shinyApp(ui, server)