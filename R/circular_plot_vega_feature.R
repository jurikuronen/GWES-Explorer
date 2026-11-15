# Creates the feature-view marks and feature-link tooltip.
.circular_plot_vega_feature_marks <- function() {
    list(
        .circular_plot_vega_feature_marks_background(1),
        .circular_plot_vega_feature_marks_text(1),
        .circular_plot_vega_feature_marks_arcs(1),
        .circular_plot_vega_feature_marks_background(2),
        .circular_plot_vega_feature_marks_text(2),
        .circular_plot_vega_feature_marks_arcs(2),
        .circular_plot_vega_feature_marks_hover_background(),
        .circular_plot_vega_feature_marks_hover_text()
    )
}

# Creates feature-view datasets with positions and spans for both views.
.circular_plot_vega_feature_data <- function(feature_data) {
    feature_span_fraction <- 1 - .settings$circular_plot_feature_gap_fraction
    region_angle_expr <- .vega_data_query("region_data", "datum.region - 1", "angle")
    list(
        list(
            name = "feature_data",
            values = feature_data,
            transform = list(
                # Feature spans in degrees.
                .vega_formula("angle_span_1",
                              paste0(feature_span_fraction, " * feature_view_1_degrees * datum.position_step_size")),
                .vega_formula("angle_span_2",
                              paste0(feature_span_fraction, " * feature_view_2_degrees * datum.position_step_size")),
                # Feature center angles in degrees.
                .vega_formula("angle_1",
                              paste0("(",
                                     region_angle_expr,
                                     " + feature_view_1_rotation",
                                     " + feature_view_1_degrees * (datum.position_fraction - 0.5)) % 360")),
                .vega_formula("angle_2",
                              paste0("(",
                                     region_angle_expr,
                                     " + feature_view_2_rotation",
                                     " + feature_view_2_degrees * (datum.position_fraction - 0.5)) % 360")),
                .vega_formula("x_1", "center_x + feature_view_1_radius * cos(PI * datum.angle_1 / 180)"),
                .vega_formula("y_1", "center_y + feature_view_1_radius * sin(PI * datum.angle_1 / 180)"),
                .vega_formula("x_2", "center_x + feature_view_2_radius * cos(PI * datum.angle_2 / 180)"),
                .vega_formula("y_2", "center_y + feature_view_2_radius * sin(PI * datum.angle_2 / 180)"),
                # Boolean values indicating whether each feature view's center is on the left half of the circle.
                .vega_formula("leftside_1",
                              paste0("inrange((",
                                     region_angle_expr,
                                     " + feature_view_1_rotation) % 360, [90, 270])")),
                .vega_formula("leftside_2",
                              paste0("inrange((",
                                     region_angle_expr,
                                     " + feature_view_2_rotation) % 360, [90, 270])"))
            )
        ),
        .vega_filtered_data("feature_data_selected_1", "feature_data", .is_selected_region("datum.region", 1)),
        .vega_filtered_data("feature_data_selected_2", "feature_data", .is_selected_region("datum.region", 2)),
        .vega_filtered_data("feature_data_selected_region_1", "region_data", .is_selected_region("datum.id", 1)),
        .vega_filtered_data("feature_data_selected_region_2", "region_data", .is_selected_region("datum.id", 2))
    )
}

# Creates feature labels for a feature view.
.circular_plot_vega_feature_marks_text <- function(selection) {
    leftside <- paste0("datum.leftside_", selection)

    # Align and offset labels to extend inward or outward from the feature arcs.
    align_expr <- paste0("feature_view_",
                         selection,
                         "_flip_inwards ? (",
                         leftside,
                         " ? 'left' : 'right') : (",
                         leftside,
                         " ? 'right' : 'left')")
    text_dx <- paste0("feature_view_",
                      selection,
                      "_flip_inwards ? (",
                      leftside,
                      " ? 7 : -7) : (",
                      leftside,
                      " ? -2 : 2)")
    list(
        type = "text",
        from = list(data = paste0("feature_data_selected_", selection)),
        name = paste0("feature_text_", selection),
        interactive = TRUE,
        encode = list(
            enter = list(
                text = list(field = "feature"),
                baseline = list(value = "middle"),
                tooltip = .vega_get_feature_tooltip()
            ),
            update = list(
                x = list(field = paste0("x_", selection)),
                y = list(field = paste0("y_", selection)),
                dx = list(signal = text_dx),
                angle = list(signal = paste0("datum.angle_", selection, " + datum.leftside_", selection, " * 180")),
                align = list(signal = align_expr),
                fontSize = list(signal = "feature_label_text_size"),
                fontWeight = list(
                    list(test = .is_selected_feature("datum.feature_row", selection), value = "bold"),
                    list(value = "normal")
                ),
                fill = list(value = "black"),
                opacity = list(value = 1)
            )
        )
    )
}

# Creates selectable feature arcs for a feature view.
.circular_plot_vega_feature_marks_arcs <- function(selection) {
    list(
        type = "arc",
        from = list(data = paste0("feature_data_selected_", selection)),
        name = paste0("feature_arc_", selection),
        interactive = TRUE,
        encode = list(
            enter = list(
                fill = list(signal = "feature_color"),
                tooltip = .vega_get_feature_tooltip()
            ),
            update = list(
                x = list(signal = "center_x"),
                y = list(signal = "center_y"),
                # Convert feature angles to radians and add PI / 2 to match Vega's arc angles.
                startAngle = list(signal = paste0("PI / 2 + (datum.angle_",
                                                  selection,
                                                  " - datum.angle_span_",
                                                  selection,
                                                  " / 2) * PI / 180")),
                endAngle = list(signal = paste0("PI / 2 + (datum.angle_",
                                                selection,
                                                " + datum.angle_span_",
                                                selection,
                                                " / 2) * PI / 180")),
                innerRadius = list(signal = paste0("feature_view_", selection, "_radius - feature_arc_thickness")),
                outerRadius = list(signal = paste0("feature_view_", selection, "_radius")),
                strokeOpacity = list(value = 0),
                fillOpacity = list(
                    list(test = .is_selected_feature("datum.feature_row", selection),
                         signal = "region_feature_selected_opacity"),
                    list(test = .feature_selection_is_set(selection), signal = "region_feature_inactive_opacity"),
                    list(signal = "region_feature_default_opacity")
                )
            )
        )
    )
}

# Creates text for the feature-link tooltip.
.circular_plot_vega_feature_marks_hover_text <- function() {
    list(
        type = "text",
        from = list(data = "feature_data"),
        name = "feature_hover_text",
        interactive = FALSE,
        encode = list(
            enter = list(
                text = list(field = "features_linked_to"),
                baseline = list(value = "middle")
            ),
            update = list(
                # Show the tooltip on the opposite side of the plot from the hovered feature.
                x = list(signal = "center_x - ((hovered_feature_view === 1 ? datum.x_1 : datum.x_2) - center_x) / 2"),
                y = list(signal = paste("center_y - datum.features_linked_to_line_count *",
                                      "feature_link_tooltip_text_size / 2")),
                align = list(value = "center"),
                fontSize = list(signal = "feature_link_tooltip_text_size"),
                fontWeight = list(value = "normal"),
                fill = list(value = "black"),
                opacity = list(
                    list(test = .is_hovered_feature("datum.feature_row"), value = 1),
                    list(value = 0)
                )
            )
        )
    )
}

# Creates the background for the feature-link tooltip.
.circular_plot_vega_feature_marks_hover_background <- function() {
    list(
        type = "rect",
        from = list(data = "feature_data"),
        name = "feature_hover_background",
        interactive = FALSE,
        encode = list(
            enter = list(
                fill = list(value = .settings$circular_plot_background_color),
                stroke = list(value = "#000000"),
                strokeWidth = list(value = 0.5),
                cornerRadius = list(value = 5)
            ),
            update = list(
                # Show the tooltip on the opposite side of the plot from the hovered feature.
                xc = list(signal = "center_x - ((hovered_feature_view === 1 ? datum.x_1 : datum.x_2) - center_x) / 2"),
                y = list(signal = paste("center_y - datum.features_linked_to_line_count *",
                                        "feature_link_tooltip_text_size / 2 -",
                                        "feature_link_tooltip_text_size")),
                # Scale the background with the text size and number of lines.
                width = list(signal = "25 * feature_link_tooltip_text_size"),
                height = list(
                    signal = paste("datum.features_linked_to_line_count * (feature_link_tooltip_text_size + 2) +",
                                   "feature_link_tooltip_text_size")
                ),
                strokeOpacity = list(
                    list(test = "datum.features_linked_to_line_count === 0", value = 0),
                    list(test = .is_hovered_feature("datum.feature_row"), signal = "background_opacity"),
                    list(value = 0)
                ),
                fillOpacity = list(
                    list(test = "datum.features_linked_to_line_count === 0", value = 0),
                    list(test = .is_hovered_feature("datum.feature_row"), signal = "background_opacity"),
                    list(value = 0)
                )
            )
        )
    )
}

# Creates the background for a feature view.
.circular_plot_vega_feature_marks_background <- function(selection) {
    view_degrees <- paste0("feature_view_", selection, "_degrees")
    rotation <- paste0("feature_view_", selection, "_rotation")
    # The region's feature spacing.
    position_step_size_expr <- .vega_data_query(
        paste0("feature_data_selected_", selection), 0, "position_step_size"
    )
    list(
        type = "arc",
        from = list(data = paste0("feature_data_selected_region_", selection)),
        name = paste0("feature_background_", selection),
        interactive = TRUE,
        encode = list(
            enter = list(
                fill = list(value = .settings$circular_plot_background_color),
                stroke = list(value = "#000000"),
                strokeWidth = list(value = 0.5),
                fillOpacity = list(signal = "background_opacity"),
                strokeOpacity = list(value = 0.4)
            ),
            update = list(
                x = list(signal = "center_x"),
                y = list(signal = "center_y"),
                # Extends the background past the first/last features by subtracting/adding an extra feature spacing.
                startAngle = list(signal = paste0("PI / 2 + (datum.angle + ",
                                                  rotation,
                                                  " - ",
                                                  view_degrees,
                                                  " / 2 - ",
                                                  position_step_size_expr,
                                                  " * ",
                                                  view_degrees,
                                                  ") * PI / 180")),
                endAngle = list(signal = paste0("PI / 2 + (datum.angle + ",
                                                rotation,
                                                " + ",
                                                view_degrees,
                                                " / 2 + ",
                                                position_step_size_expr,
                                                " * ",
                                                view_degrees,
                                                ") * PI / 180")),
                # Extends the background for the feature labels by some constant factors.
                outerRadius = list(signal = paste0("feature_view_",
                                                   selection,
                                                   "_radius + 20 + feature_label_text_size * 9 * !feature_view_",
                                                   selection,
                                                   "_flip_inwards")),
                innerRadius = list(signal = paste0("max(0, feature_view_",
                                                   selection,
                                                   "_radius - 20 - feature_label_text_size * 9 * feature_view_",
                                                   selection,
                                                   "_flip_inwards)"))
            )
        )
    )
}
