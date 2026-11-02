# Returns an expression for an outlier position's angle in a feature view.
.position_angle_expr <- function(selection) {
    feature_angle <- .vega_data_query("feature_data", "datum.feature_row - 1", paste0("angle_", selection))
    feature_angle_span <- .vega_data_query("feature_data", "datum.feature_row - 1", paste0("angle_span_", selection))
    return(paste0("(", feature_angle, " + (datum.position_in_feature - 0.5) * ", feature_angle_span, ")"))
}

# Creates a Vega color scale definition from a dataset field and a color scheme.
.vega_color_scale <- function(name, type, data, field, scheme) {
    list(name = name,
         type = type,
         domain = list(data = data, field = field),
         range = list(scheme = scheme))
}

# Creates a Vega formula transform that calculates an expression and stores the result under the given field name.
.vega_formula <- function(name, expr, initonly = FALSE) {
    list(type = "formula",
         as = name,
         expr = expr,
         initonly = initonly)
}

# Creates a named Vega dataset containing source rows that satisfy the filter expression.
.vega_filtered_data <- function(name, source, filter_expr) {
    list(name = name,
         source = source,
         transform = list(list(type = "filter",
                               expr = filter_expr)))
}

# Returns an expression that reads a field from a Vega dataset at the given zero-based index.
.vega_data_query <- function(data, index, field) {
    paste0("data('", data, "')[", index, "].", field)
}

# Creates a tooltip showing feature information and outlier link counts.
.vega_get_feature_tooltip <- function() {
    list(signal = paste("{title: datum.feature,",
                        "'Location': datum.start + '-' + datum.end,",
                        "'Outliers': datum.outlier_count,",
                        "'Linked to': datum.linked_feature_count,",
                        "'Self-links': datum.self_link_count}"))
}

# Creates the initial Vega specification for the circular plot,
# before feature and outlier position data and marks are added.
.circular_plot_vega_spec <- function(region_hierarchy, region_links) {
    vegawidget::as_vegaspec(list(
        `$schema` = "https://vega.github.io/schema/vega/v5.json",
        width = .settings$circular_plot_size,
        height = .settings$circular_plot_size,
        autosize = "none",
        padding = .settings$circular_plot_padding,
        signals = .circular_plot_vega_signals(),
        data = .circular_plot_vega_region_data(region_hierarchy, region_links),
        marks = .circular_plot_vega_region_marks(),
        scales = .circular_plot_vega_region_scales()
    ))
}

# Build Boolean expressions for Vega.
.or <- function(expr1, expr2) {
    paste0("(", expr1, " || ", expr2, ")")
}
.and <- function(expr1, expr2) {
    paste0("(", expr1, " && ", expr2, ")")
}
.negate <- function(expr) {
    paste0("(!", expr, ")")
}

# Returns an expression that checks whether a region is selected for the given feature view.
.region_selection_is_set <- function(selection) {
    paste0("(selected_region_", selection, " != null)")
}

# Returns an expression that checks whether a region is hovered.
.is_hovered_region <- function(element) {
    paste0("(", element, " === hovered_region)")
}

# Returns an expression that checks whether the given region is selected for the given feature view.
.is_selected_region <- function(element, selection) {
    paste0("(", element, " === selected_region_", selection, ")")
}

# Returns an expression that checks whether the given region is selected in either feature view.
.is_one_of_selected_regions <- function(element) {
    .or(.is_selected_region(element, 1),
        .is_selected_region(element, 2))
}

# Returns an expression that checks whether either feature view has a selected region.
.some_region_is_selected <- function() {
    .or(.region_selection_is_set(1),
        .region_selection_is_set(2))
}

# Returns an expression that checks whether both feature views have a selected region.
.both_regions_are_selected <- function() {
    .and(.region_selection_is_set(1),
         .region_selection_is_set(2))
}

# Returns an expression that checks whether exactly one feature view has a selected region.
.only_one_region_is_selected <- function() {
    .and(.some_region_is_selected(),
         .negate(.both_regions_are_selected()))
}

# Returns an expression that checks whether a region link connects both selected regions.
.region_link_is_selected <- function() {
    .or(.and(.is_selected_region("parent.source", 1),
             .is_selected_region("parent.target", 2)),
        .and(.is_selected_region("parent.source", 2),
             .is_selected_region("parent.target", 1)))
}

# Returns an expression that checks whether a region link connects to a selected region.
.region_link_is_connected_to_selected_region <- function() {
    .or(.is_one_of_selected_regions("parent.source"),
        .is_one_of_selected_regions("parent.target"))
}

# Returns an expression that checks whether a region link connects to the hovered region.
.region_link_is_connected_to_hovered_region <- function() {
    .or(.is_hovered_region("parent.source"),
        .is_hovered_region("parent.target"))
}

# Returns an expression that checks whether a feature is selected for the given feature view.
.feature_selection_is_set <- function(selection) {
    paste0("(selected_feature_row_", selection, " != null)")
}

# Returns an expression that checks whether a feature is hovered.
.is_hovered_feature <- function(element) {
    paste0("(", element, " === hovered_feature_row)")
}

# Returns an expression that checks whether the given feature is selected for the given feature view.
.is_selected_feature <- function(element, selection) {
    paste0("(", element, " === selected_feature_row_", selection, ")")
}

# Returns an expression that checks whether either feature view has a selected feature.
.some_feature_is_selected <- function() {
    .or(.feature_selection_is_set(1),
        .feature_selection_is_set(2))
}

# Returns an expression that checks whether both feature views have a selected feature.
.both_features_are_selected <- function() {
    .and(.feature_selection_is_set(1),
         .feature_selection_is_set(2))
}

# Returns an expression that checks whether an outlier position link connects both selected features.
.position_link_is_selected <- function() {
    .and(.is_selected_feature("datum.feature_row_1", 1),
         .is_selected_feature("datum.feature_row_2", 2))
}

# Returns an expression that checks whether an outlier position link connects to a selected feature.
.position_link_is_connected_to_selected_feature <- function() {
    .or(.is_selected_feature("datum.feature_row_1", 1),
        .is_selected_feature("datum.feature_row_2", 2))
}
