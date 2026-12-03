source("../test_helpers.R", local = TRUE)

test_that(".read_data loads the Maela example", {
    data <- new.env(parent = emptyenv())
    result <- .read_data(
        data = data,
        outliers_file = test_example_file("maela_outliers.outliers"),
        tree_file = test_example_file("maela_tree.nex"),
        fasta_file = test_example_file("maela_fasta.fasta"),
        loci_file = test_example_file("maela_loci.loci"),
        phenotype_file = test_example_file("maela_phenotypes.csv"),
        gff_file = test_example_file("maela_gff.gff3"),
        region_group_count = 12,      # Fixed .settings$circular_plot_region_group_count value.
        regions_per_group_count = 10  # Fixed .settings$circular_plot_regions_per_group_count value.
    )

    expect_identical(result$status, .STATUS_SUCCESS)
    expect_identical(nrow(data$outliers), 21627L)
    expect_identical(nrow(data$outliers_direct), 172L)
    expect_s3_class(data$tree, "phylo")
    expect_identical(dim(data$msa), c(3042L, 304L))
    expect_identical(dim(data$phenotype), c(3085L, 2L))

    # The first direct pair in the Maela outliers file is (1601843, 1891918).
    expect_identical(data$outliers_direct$Pos_1_feature[1], "SPN23F_RS08380")
    expect_identical(data$outliers_direct$Pos_2_feature[1], "SPN23F_RS09935")

    feature_data <- test_get_vega_dataset(data$circular_plot_spec, "feature_data")$values
    position_data <- test_get_vega_dataset(data$circular_plot_spec, "position_data")$values
    position_links <- test_get_vega_dataset(data$circular_plot_spec, "position_links")$values

    expect_identical(feature_data$feature, data$gff$Name)
    expect_identical(nrow(position_data), 272L)
    expect_equal(nrow(position_links), 2 * nrow(data$outliers_direct))

    # Vega indices are 0-based.
    from_positions <- position_data$position[position_links$position_data_index_1 + 1]
    to_positions <- position_data$position[position_links$position_data_index_2 + 1]
    direct_link_rows <- seq(1, nrow(position_links), by = 2)
    reverse_link_rows <- direct_link_rows + 1
    expect_identical(from_positions[direct_link_rows], data$outliers_direct$Pos_1)
    expect_identical(to_positions[direct_link_rows], data$outliers_direct$Pos_2)
    expect_identical(from_positions[reverse_link_rows], data$outliers_direct$Pos_2)
    expect_identical(to_positions[reverse_link_rows], data$outliers_direct$Pos_1)

    expected_self_links <- sum(data$outliers_direct$Pos_1_feature_row ==
                               data$outliers_direct$Pos_2_feature_row)
    expect_equal(sum(feature_data$self_link_count), expected_self_links)
    expect_equal(sum(feature_data$outlier_count),
                 2L * nrow(data$outliers_direct) - expected_self_links)
})
