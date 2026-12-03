test_gff <- data.frame(
    start = c(1, 12, 23),
    end = c(11, 22, 23),
    feature_region_ids = c(1L, 2L, 2L)
)
test_outliers_direct <- data.frame(
    Pos_1 = c(11L, 6L, 1L, 12L),
    Pos_2 = c(12L, 23L, 23L, 23L),
    Pos_1_feature_row = c(1L, 1L, 1L, 2L),
    Pos_2_feature_row = c(2L, 3L, 3L, 3L),
    MI = c(0.9, 0.8, 0.7, 0.4)
)
test_outliers_direct$Pos_1_region <- test_gff$feature_region_ids[test_outliers_direct$Pos_1_feature_row]
test_outliers_direct$Pos_2_region <- test_gff$feature_region_ids[test_outliers_direct$Pos_2_feature_row]

test_that(".create_position_data keeps the highest MI for each position", {
    result <- .create_position_data(test_outliers_direct, test_gff, region_count = 2)

    # Position 12 occurs in both columns, with MI 0.9 and 0.4.
    expect_identical(result$position, c(11L, 6L, 1L, 12L, 23L))
    expect_equal(result$weight, c(0.9, 0.8, 0.7, 0.9, 0.8))
    expect_identical(result$feature_row, c(1L, 1L, 1L, 2L, 3L))
    expect_identical(result$region, c(1L, 1L, 1L, 2L, 2L))
})

test_that(".create_position_data uses the position margin", {
    result <- .create_position_data(test_outliers_direct, test_gff, region_count = 2)

    margin <- .settings$circular_plot_position_margin_fraction
    expect_equal(result$position_in_feature[result$position == 1], margin)
    expect_equal(result$position_in_feature[result$position == 6], 0.5)
    expect_equal(result$position_in_feature[result$position == 11], 1 - margin)
})

# Regression test for a division by zero bug.
test_that(".create_position_data centers outliers in one-base features", {
    result <- .create_position_data(test_outliers_direct, test_gff, region_count = 2)

    expect_equal(result$position_in_feature[result$position == 23], 0.5)
})
