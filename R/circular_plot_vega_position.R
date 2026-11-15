# Creates the outlier position and link datasets for the feature views.
.circular_plot_vega_position_data_and_links <- function(position_data, position_links) {
    c(
        .circular_plot_vega_position_data(position_data),
        .circular_plot_vega_position_links(position_links)
    )
}

# Creates outlier position markers and links for the feature views.
.circular_plot_vega_position_marks <- function() {
    list(
        .circular_plot_vega_position_marks_symbols(1),
        .circular_plot_vega_position_marks_symbols(2),
        .circular_plot_vega_position_marks_links()
    )
}

# Creates outlier position datasets with coordinates for both feature views.
.circular_plot_vega_position_data <- function(position_data) {
    list(
        list(
            name = "position_data",
            values = position_data,
            transform = list(
                # Outlier position angles in degrees.
                .vega_formula("angle_1", .position_angle_expr(1)),
                .vega_formula("angle_2", .position_angle_expr(2)),
                # Position outlier markers along the inner edge of the feature arcs.
                .vega_formula(
                    "x_1",
                    "center_x + (feature_view_1_radius - feature_arc_thickness) * cos(PI * datum.angle_1 / 180)"
                ),
                .vega_formula(
                    "y_1",
                    "center_y + (feature_view_1_radius - feature_arc_thickness) * sin(PI * datum.angle_1 / 180)"
                ),
                .vega_formula(
                    "x_2",
                    "center_x + (feature_view_2_radius - feature_arc_thickness) * cos(PI * datum.angle_2 / 180)"
                ),
                .vega_formula(
                    "y_2",
                    "center_y + (feature_view_2_radius - feature_arc_thickness) * sin(PI * datum.angle_2 / 180)"
                ),
                .vega_formula("feature",
                              .vega_data_query("feature_data", "datum.feature_row - 1", "feature"))
            )
        ),
        .vega_filtered_data("position_data_selected_1",
                            "position_data",
                            .is_selected_region("datum.region", 1)),
        .vega_filtered_data("position_data_selected_2",
                            "position_data",
                            .is_selected_region("datum.region", 2))
    )
}

# Creates outlier position-link datasets for the feature views.
.circular_plot_vega_position_links <- function(position_links) {
    list(
        list(
            name = "position_links",
            values = position_links,
            transform = list(
                # Set coordinates for outlier links between two feature views.
                .vega_formula("x_1", .vega_data_query("position_data", "datum.position_data_index_1", "x_1")),
                .vega_formula("y_1", .vega_data_query("position_data", "datum.position_data_index_1", "y_1")),
                .vega_formula("x_2", .vega_data_query("position_data", "datum.position_data_index_2", "x_2")),
                .vega_formula("y_2", .vega_data_query("position_data", "datum.position_data_index_2", "y_2"))
            )
        ),
        .vega_filtered_data("position_links_selected",
                            "position_links",
                            .and("show_position_links",
                                 .and(.is_selected_region("datum.region_1", 1),
                                      .is_selected_region("datum.region_2", 2))))
    )
}

# Creates outlier position markers for a feature view.
.circular_plot_vega_position_marks_symbols <- function(selection) {
    list(
        type = "symbol",
        name = paste0("position_symbol_", selection),
        from = list(data = paste0("position_data_selected_", selection)),
        interactive = TRUE,
        encode = list(
            enter = list(
                fill = list(value = .settings$circular_plot_position_marker_fill_color),
                stroke = list(value = .settings$circular_plot_position_marker_outline_color),
                strokeWidth = list(value = 0.5),
                tooltip = list(signal = "{title: datum.position, 'Located in': datum.feature}")
            ),
            update = list(
                x = list(field = paste0("x_", selection)),
                y = list(field = paste0("y_", selection)),
                size = list(signal = "datum.weight * circle_radius / 16"),
                opacity = list(value = 1)
            )
        )
    )
}

# Creates links between outlier positions in the two feature views.
.circular_plot_vega_position_marks_links <- function() {
    list(
        type = "rule",
        from = list(data = "position_links_selected"),
        encode = list(
            enter = list(
                strokeDash = list(value = c(1, 0))
            ),
            update = list(
                x = list(field = "x_1"),
                y = list(field = "y_1"),
                x2 = list(field = "x_2"),
                y2 = list(field = "y_2"),
                # Individual positions can't be selected in the circular plot, so position-link selection is
                # inferred through feature selection.
                # The typical use-case is to select an outlier pair, which automatically selects their features.
                stroke = list(
                    list(test = .position_link_is_selected(),
                         value = .settings$circular_plot_position_link_selected_color),
                    list(test = .and(.position_link_is_connected_to_selected_feature(),
                                     .negate(.both_features_are_selected())),
                         value = .settings$circular_plot_position_link_active_color),
                    list(test = .some_feature_is_selected(),
                         value = .settings$circular_plot_position_link_inactive_color),
                    list(value = .settings$circular_plot_position_link_default_color)
                ),
                strokeWidth = list(field = "weight"),
                strokeOpacity = list(
                    list(test = .position_link_is_selected(), signal = "position_link_selected_opacity"),
                    list(test = .both_features_are_selected(), signal = "position_link_inactive_opacity"),
                    list(test = .position_link_is_connected_to_selected_feature(),
                         signal = "position_link_active_opacity"),
                    list(signal = "position_link_default_opacity")
                )
            )
        )
    )
}
