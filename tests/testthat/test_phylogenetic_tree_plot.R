# Creates test data for the tree plot.
test_create_tree_plot_data <- function() {
    data <- new.env(parent = emptyenv())

    data$tree <- ape::read.tree(text = "(S1:1,S2:1);")
    sample_names <- data$tree$tip.label
    #  Sample    1    2    3
    #    S1      R    -    G
    #    S2      G    N    C
    data$msa <- matrix(
        c("R", "G", "-", "N", "G", "C"),
        nrow = 2,
        dimnames = list(sample_names, c("1", "2", "3"))
    )
    data$phenotype <- data.frame(
        Encapsulation = c("Encapsulated", "Encapsulated"),
        Resistance = c("Non-susceptible", "Susceptible"),
        row.names = sample_names
    )
    # Sample 3 will not get drawn.
    data$outliers_direct <- data.frame(Pos_1 = 1, Pos_2 = 2)
    data
}

# Creates the input data selections for the .create_phylogenetic_tree_plot function.
test_create_test_input <- function(selected_outlier_rows = integer(), phenotype_column = 0) {
    list(
        select_phenotype = phenotype_column,
        outliers_table_rows_selected = selected_outlier_rows,
        tree_heatmap_column_label_angle = .settings$tree_heatmap_column_label_angle,
        tree_heatmap_column_label_offset_x = .settings$tree_heatmap_column_label_offset_x,
        tree_heatmap_column_label_offset_y = .settings$tree_heatmap_column_label_offset_y,
        tree_heatmap_column_label_font_size = .settings$tree_heatmap_column_label_font_size,
        tree_legend_text_size = .settings$tree_legend_text_size,
        tree_legend_key_size = .settings$tree_legend_key_size,
        tree_plot_bottom_margin_multiplier = .settings$tree_plot_bottom_margin_multiplier
    )
}

# Draws the tree plot with the given selections.
test_draw_tree_plot <- function(data, input) {
    # Regression check: drawing heatmaps used to output warnings.
    testthat::expect_silent({
        plot <- .create_phylogenetic_tree_plot(data, input)
        result <- ggplot2::ggplot_build(plot)
    })
    testthat::expect_s3_class(plot, "ggtree")
    result
}

# Get the heatmap layers added by the .create_phylogenetic_tree_plot function.
test_get_heatmap_layers <- function(plot) {
    which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomTile"), TRUE))
}

# Verifies that the drawn heatmap contains the expected values for each sample and column.
test_verify_heatmap_data <- function(layer, expected_heatmap) {
    observed_values <- paste(layer$data$lab, layer$data$variable, layer$data$value)

    # Convert expected_heatmap, which is:
    #     expected_heatmap:
    #             1    2
    #       S1    A    G
    #       S2    C    T
    # to c("S1 1 A", "S2 1 C", "S1 2 G", "S2 2 T" to compare with observed_values.
    expected_values <- paste(
        rep(rownames(expected_heatmap), times = ncol(expected_heatmap)),
        rep(colnames(expected_heatmap), each = nrow(expected_heatmap)),
        as.matrix(expected_heatmap)
    )

    testthat::expect_identical(sort(observed_values), sort(expected_values))
}

test_that(".create_phylogenetic_tree_plot returns the base tree without selections", {
    data <- test_create_tree_plot_data()
    input <- test_create_test_input()

    result <- test_draw_tree_plot(data, input)

    expect_length(test_get_heatmap_layers(result$plot), 0)
})

test_that(".create_phylogenetic_tree_plot draws the phenotype column", {
    data <- test_create_tree_plot_data()
    input <- test_create_test_input(phenotype_column = 2)

    result <- test_draw_tree_plot(data, input)

    layers <- test_get_heatmap_layers(result$plot)
    expect_length(layers, 1)
    test_verify_heatmap_data(result$plot$layers[[layers[1]]], data$phenotype["Resistance"])
})

test_that(".create_phylogenetic_tree_plot draws the MSA columns", {
    data <- test_create_tree_plot_data()
    input <- test_create_test_input(selected_outlier_rows = 1)

    result <- test_draw_tree_plot(data, input)

    layers <- test_get_heatmap_layers(result$plot)
    expect_length(layers, 1)
    test_verify_heatmap_data(result$plot$layers[[layers[1]]], data$msa[, c("1", "2")])
})

test_that(".create_phylogenetic_tree_plot draws both heatmaps", {
    data <- test_create_tree_plot_data()
    input <- test_create_test_input(selected_outlier_rows = 1, phenotype_column = 1)

    result <- test_draw_tree_plot(data, input)

    layers <- test_get_heatmap_layers(result$plot)
    expect_length(layers, 2)
    test_verify_heatmap_data(result$plot$layers[[layers[1]]], data$phenotype["Encapsulation"])
    test_verify_heatmap_data(result$plot$layers[[layers[2]]], data$msa[, c("1", "2")])
})

test_that(".create_phylogenetic_tree_plot uses the configured MSA colors", {
    data <- test_create_tree_plot_data()
    input <- test_create_test_input(selected_outlier_rows = 1)

    result <- test_draw_tree_plot(data, input)

    layers <- test_get_heatmap_layers(result$plot)
    expect_length(layers, 1)

    s1_y <- result$plot$data$y[which(result$plot$data$label == "S1")]
    s2_y <- result$plot$data$y[which(result$plot$data$label == "S2")]

    layer_data <- result$data[[layers]]
    column_1 <- layer_data[layer_data$x == min(layer_data$x), ]
    column_2 <- layer_data[layer_data$x == max(layer_data$x), ]

    # S1 has R at position 1 and a gap at position 2.
    expect_identical(column_1$fill[column_1$y == s1_y], .settings$tree_msa_other_symbol_color)
    expect_identical(column_2$fill[column_2$y == s1_y], .settings$tree_msa_gap_and_n_color)
    # S2 has G at position 1 and N at position 2.
    expect_identical(column_1$fill[column_1$y == s2_y], .settings$tree_msa_nucleotide_colors[["G"]])
    expect_identical(column_2$fill[column_2$y == s2_y], .settings$tree_msa_gap_and_n_color)
})
