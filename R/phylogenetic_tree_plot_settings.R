# Phylogenetic tree plot settings.
.settings$tree_plot_bottom_margin_multiplier     <- 5
.settings$tree_heatmap_column_label_angle        <- 30
.settings$tree_heatmap_column_label_font_size    <- 5
.settings$tree_heatmap_column_label_offset_x     <- 0.05
.settings$tree_heatmap_column_label_offset_y     <- 100
.settings$tree_legend_text_size                  <- 14
.settings$tree_legend_key_size                   <- 1.4

# Colors for A, C, G, and T in the MSA heatmap.
.settings$tree_msa_nucleotide_colors <- stats::setNames(
    viridis::viridis(4),
    c("A", "C", "G", "T")
)

# Color for gaps (-) and unspecified bases (N) in the MSA heatmap.
.settings$tree_msa_gap_and_n_color <- "white"

# Color for other MSA symbols.
.settings$tree_msa_other_symbol_color <- "grey50"
