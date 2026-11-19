test_that(".create_position_data keeps the highest-MI row for each position", {
    data <- new.env(parent = emptyenv())
    data$gff <- data.frame(
        start = c(1, 102, 203),
        end = c(101, 202, 303),
        Name = c("gene1", "gene2", "gene3")
    )
    data$outliers_direct <- data.frame(
        Pos_1 = c(11L, 11L, 96L),
        Pos_2 = c(152L, 253L, 208L),
        Pos_1_feature_row = c(1L, 1L, 1L),
        Pos_2_feature_row = c(2L, 3L, 3L),
        Pos_1_region = c(1L, 1L, 1L),
        Pos_2_region = c(2L, 3L, 3L),
        MI = c(0.4, 0.9, 0.6)
    )

    result <- .create_position_data(data$outliers_direct, data$gff)

    # Position 11 occurs in rows 1 and 2. Row 2 is retained because its MI is higher.
    # The remaining positions are sorted by their circular-plot region.
    expected_outlier_positions <- c(11L, 96L, 152L, 253L, 208L)
    expected_feature_rows <- c(1L, 1L, 2L, 3L, 3L)
    expect_identical(result$position, expected_outlier_positions)
    expect_identical(result$feature_row, expected_feature_rows)
    expect_identical(result$region, c(1L, 1L, 2L, 3L, 3L))

    # Expect outlier positions to be rescaled within their features using the configured margin.
    position_margin <- .settings$circular_plot_position_margin_fraction
    expected_features <- data$gff[expected_feature_rows, ]
    expected_fractions <- mapply(
        .rescale_values,
        values = expected_outlier_positions,
        target_min = position_margin,
        target_max = 1 - position_margin,
        source_min = expected_features$start,
        source_max = expected_features$end
    )
    expect_equal(result$position_in_feature, expected_fractions)
})

test_that(".create_position_data calculates outlier positions correctly in one-base features", {
    gff <- data.frame(start = c(100, 101), end = c(100, 200))
    direct_outliers <- data.frame(
        Pos_1 = 100L, Pos_1_feature_row = 1L, Pos_1_region = 1L,
        Pos_2 = 101L, Pos_2_feature_row = 2L, Pos_2_region = 2L,
        MI = 0.8
    )

    result <- .create_position_data(direct_outliers, gff)

    expect_equal(result$position_in_feature[result$position == 100L], 0.5)
    expect_equal(result$position_in_feature[result$position == 101L], .settings$circular_plot_position_margin_fraction)
})
