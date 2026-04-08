library(dplyr)
library(sf)
library(leaflet)

library(ggplot2)
library(htmltools)

# ----------------------------------------
# Convert monitoring table into sf points
# ----------------------------------------
make_points_sf <- function(df) {
  df |>
    dplyr::filter(!is.na(lon) & !is.na(lat)) |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)
}

# ----------------------------------------
# Summarize by county
# ----------------------------------------
summarize_by_county <- function(df) {
  df |>
    group_by(county) |>
    summarise(
      n_insects_total = sum(n_insects, na.rm = TRUE),
      n_positive_total = sum(n_positive, na.rm = TRUE),
      n_insects_mean = round(mean(n_insects, na.rm = TRUE), 1),
      n_positive_mean = round(mean(n_positive, na.rm = TRUE), 1),
      n_traps = n(),
      .groups = "drop"
    )
}

# ----------------------------------------
# Summarize by week
# ----------------------------------------
summarize_by_week <- function(df) {
  df |>
    group_by(week) |>
    summarise(
      total_insects = sum(n_insects, na.rm = TRUE),
      total_positive = sum(n_positive, na.rm = TRUE),
      total_traps = n(),
      .groups = "drop"
    ) |>
    arrange(week)
}

# ----------------------------------------
# Join county summaries to county polygons
# ----------------------------------------
join_counties <- function(counties_sf, summary_df) {
  counties_sf |>
    left_join(summary_df, by = "county")
}

# ----------------------------------------
# Popup text for trap points
# ----------------------------------------
make_popup <- function(df) {
  popup_txt <- paste0("<b>County:</b> ", df$county, "<br/>")
  
  if ("City" %in% names(df)) {
    popup_txt <- paste0(popup_txt, "<b>City:</b> ", df$City, "<br/>")
  } else if ("city" %in% names(df)) {
    popup_txt <- paste0(popup_txt, "<b>City:</b> ", df$city, "<br/>")
  }
  
  # Week is now the date of the collection
  popup_txt <- paste0(popup_txt, "<b>Date:</b> ", as.character(df$week), "<br/>")
  
  popup_txt <- paste0(
    popup_txt,
    "<b>Responsible:</b> ", df$responsible, "<br/>",
    "<b>Coordinates:</b> ", round(df$lat, 4), ", ", round(df$lon, 4), "<br/>",
    "<b>Insects:</b> ", df$n_insects, "<br/>",
    "<b>Phytoplasma-positive:</b> ", df$n_positive
  )
  
  return(popup_txt)
}

# ----------------------------------------
# Interactive trap map
# ----------------------------------------
trap_map <- function(points_sf) {
  leaflet(points_sf) |>
    addProviderTiles(providers$CartoDB.Positron) |>
    addCircleMarkers(
      lng = ~lon,
      lat = ~lat,
      radius = 7,
      color = "#c2bc16",
      weight = 1,
      fillColor = "#fde725",
      fillOpacity = 0.85,
      popup = ~make_popup(points_sf)
    ) |>
    addLegend(
      position = "bottomright",
      colors = "#fde725",
      labels = "Trap",
      title = "Legend"
    )
}

# ----------------------------------------
# Choropleth map: insects by county
# ----------------------------------------
insect_map <- function(counties_joined) {
  pal <- colorNumeric(
    palette = "viridis",
    domain = counties_joined$n_insects_mean,
    na.color = "#f0f0f0",
    reverse = TRUE
  )
  
  leaflet(counties_joined) |>
    addProviderTiles(providers$CartoDB.Positron) |>
    addPolygons(
      fillColor = ~pal(n_insects_mean),
      fillOpacity = 0.8,
      color = "#666666",
      weight = 1,
      popup = ~paste0(
        "<b>County:</b> ", county, "<br/>",
        "<b>Average insects per trap:</b> ", ifelse(is.na(n_insects_mean), 0, n_insects_mean), "<br/>",
        "<b>Total insects:</b> ", ifelse(is.na(n_insects_total), 0, n_insects_total), "<br/>",
        "<b>Number of traps:</b> ", ifelse(is.na(n_traps), 0, n_traps)
      )
    ) |>
    addLegend(
      pal = pal,
      values = ~n_insects_mean,
      title = "Average Insects",
      position = "bottomright"
    )
}

# ----------------------------------------
# Choropleth map: positives by county
# ----------------------------------------
positive_map <- function(counties_joined) {
  pal <- colorNumeric(
    palette = "viridis",
    domain = counties_joined$n_positive_mean,
    na.color = "#f0f0f0",
    reverse = TRUE
  )
  
  leaflet(counties_joined) |>
    addProviderTiles(providers$CartoDB.Positron) |>
    addPolygons(
      fillColor = ~pal(n_positive_mean),
      fillOpacity = 0.8,
      color = "#666666",
      weight = 1,
      popup = ~paste0(
        "<b>County:</b> ", county, "<br/>",
        "<b>Avg Phytoplasma-positive/trap:</b> ", ifelse(is.na(n_positive_mean), 0, n_positive_mean), "<br/>",
        "<b>Total Phytoplasma-positive:</b> ", ifelse(is.na(n_positive_total), 0, n_positive_total), "<br/>",
        "<b>Number of traps:</b> ", ifelse(is.na(n_traps), 0, n_traps)
      )
    ) |>
    addLegend(
      pal = pal,
      values = ~n_positive_mean,
      title = "Average Phytoplasma-positive",
      position = "bottomright"
    )
}

# ----------------------------------------
# Weekly trend chart: insects
# ----------------------------------------
insect_trend_plot <- function(df_week) {
  ggplot(df_week, aes(x = week, y = total_insects, group = 1, text = sprintf("🗓️ Week: %s<br>🐞 Total Collected: %s", format(as.Date(week), "%d/%m/%Y"), total_insects))) +
    geom_line(linewidth = 1, color = "#c2bc16") +
    geom_point(size = 3, color = "#c2bc16") +
    geom_area(aes(y = total_insects), alpha = 0.15, fill = "#c2bc16") +
    geom_text(
      data = df_week |> dplyr::slice_tail(n = 1),
      aes(label = total_insects),
      vjust = -0.8,
      color = "#c2bc16",
      fontface = "bold"
    ) +
    labs(
      title = "Weekly trend of insects collected",
      x = "Week",
      y = "Insects"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# ----------------------------------------
# Weekly trend chart: positives
# ----------------------------------------
positive_trend_plot <- function(df_week) {
  ggplot(df_week, aes(x = week, y = total_positive, group = 1, text = sprintf("🗓️ Week: %s<br>🦠 Total Positive: %s", format(as.Date(week), "%d/%m/%Y"), total_positive))) +
    geom_line(linewidth = 1, color = "#440154") +
    geom_point(size = 3, color = "#440154") +
    geom_area(aes(y = total_positive), alpha = 0.15, fill = "#440154") +
    geom_text(
      data = df_week |> dplyr::slice_tail(n = 1),
      aes(label = total_positive),
      vjust = -0.8,
      color = "#440154",
      fontface = "bold"
    ) +
    labs(
      title = "Weekly trend of Phytoplasma-positive insects",
      x = "Week",
      y = "Phytoplasma-positive"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}
