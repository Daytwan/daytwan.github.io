library(ggplot2)
library(ggiraph)
library(dplyr)
library(maps)
library(scales)
library(htmlwidgets)

# -----------------------------------------
# Geographic coordinates
# -----------------------------------------

coordinates <- data.frame(
    to = state.name,
    longitude = state.center$x,
    latitude = state.center$y
)

usa <- map_data("state")

# -----------------------------------------
# Prepare migration data
# -----------------------------------------

migration <- ca_mig_out |>
    filter(
        from != to,
        !is.na(estimate),
        estimate > 0
    ) |>
    inner_join(coordinates, by = "to") |>
    filter(!to %in% c("Alaska", "Hawaii")) |>
    mutate(
        origin_lon = -119.5,
        origin_lat = 37.2
    ) |>
    arrange(desc(estimate)) |>
    slice_head(n = 10)

# -----------------------------------------
# Create visualization
# -----------------------------------------

migration_map <- ggplot() +

    # United States map
    geom_polygon(
        data = usa,
        aes(
            x = long,
            y = lat,
            group = group
        ),
        fill = "#F1F5F9",
        color = "#CBD5E1",
        linewidth = 0.3
    ) +

    # Interactive migration curves
    geom_curve_interactive(
        data = migration,
        aes(
            x = origin_lon,
            y = origin_lat,
            xend = longitude,
            yend = latitude,
            color = estimate,
            linewidth = estimate,
            data_id = to,
            tooltip = paste0(
                "<b>California to ", to, "</b><br>",
                "Migrants: ", comma(estimate)
            )
        ),
        curvature = 0.25,
        alpha = 0.8
    ) +

    # Destination points
    geom_point_interactive(
        data = migration,
        aes(
            x = longitude,
            y = latitude,
            color = estimate,
            data_id = to,
            tooltip = paste0(
                "<b>", to, "</b><br>",
                "Migrants: ", comma(estimate)
            )
        ),
        size = 3
    ) +

    # California origin point
    annotate(
        "point",
        x = -119.5,
        y = 37.2,
        color = "#7F1D1D",
        size = 5
    ) +

    # California label
    annotate(
        "text",
        x = -119.5,
        y = 35.5,
        label = "California",
        fontface = "bold",
        size = 3.5
    ) +

    # -------------------------------------
    # Color gradient and legend
    # -------------------------------------

    scale_color_gradient(
        name = "Number of Migrants",
        low = "#FCA5A5",
        high = "#991B1B",
        labels = label_comma(),
        breaks = breaks_pretty(n = 5),
        guide = guide_colorbar(
            direction = "horizontal",
            display = "rectangles",
            nbin = 100,
            theme = theme(
                legend.title.position = "top",
                legend.key.width = grid::unit(8, "cm"),
                legend.key.height = grid::unit(0.4, "cm")
            )
        ), limits = shared_limits
    ) +

    # Scale migration line thickness
    scale_linewidth_continuous(
        range = c(0.4, 3.5),
        guide = "none"
    ) +

    # Maintain map proportions
    coord_fixed(1.3) +

    # -------------------------------------
    # Titles and annotations
    # -------------------------------------

    labs(
        title = "Leaving California",
        subtitle = "Top 10 contiguous-state destinations, 2024",
        caption = "Source: American Community Survey (ACS)"
    ) +

    theme_void(base_size = 12) +

    theme(
        plot.title = element_text(
            size = 24,
            face = "bold",
            color = "#172033",
            hjust = 0.5
        ),
        plot.subtitle = element_text(
            size = 12,
            color = "#64748B",
            hjust = 0.5
        ),
        plot.caption = element_text(
            size = 9,
            color = "#64748B",
            hjust = 1
        ),
        legend.position = "bottom",
        legend.justification = "center",
        legend.title = element_text(
            size = 11,
            face = "bold",
            hjust = 0.5
        ),
        legend.text = element_text(size = 10),
        plot.background = element_rect(
            fill = "white",
            color = NA
        ),
        plot.margin = margin(15, 20, 15, 20)
    )

# -----------------------------------------
# Configure interactivity
# -----------------------------------------

interactive_map <- girafe(
    ggobj = migration_map,
    width_svg = 12,
    height_svg = 7,
    options = list(
        opts_hover(
            css = "opacity: 1;"
        ),
        opts_hover_inv(
            css = "opacity: 0.12;"
        ),
        opts_tooltip(
            css = paste0(
                "background-color: #172033;",
                "color: white;",
                "padding: 12px;",
                "border-radius: 6px;",
                "font-size: 13px;",
                "font-family: Arial;"
            )
        ),
        opts_zoom(max = 4),
        opts_sizing(
            rescale = TRUE,
            width = 1
        )
    )
)

# Display interactive map
interactive_map

# -----------------------------------------
# Export standalone HTML
# -----------------------------------------

saveWidget(
    interactive_map,
    "california_migration_map.html",
    selfcontained = TRUE
)
