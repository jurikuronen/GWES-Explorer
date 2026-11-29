source("../test_helpers.R", local = TRUE)

test_gff_feature_1 <- "feature_1"
test_gff_feature_2 <- "feature_2"
test_gff_igr <- "IGR_0k"

# Expected error messages.
test_invalid_source_range_error <- "Source range must have finite limits with source_min < source_max."
test_invalid_target_range_error <- "Target range must have finite limits with target_min < target_max."

# Creates and precomputes circular plot test data.
test_create_circular_plot_data <- function() {
    test_set_region_counts(groups = 1, regions_per_group = 2) # nolint: object_usage_linter
    data <- new.env(parent = emptyenv())

    data$outliers <- data.frame(
        Pos_1 = c(50L, 100L, 275L),
        Pos_2 = c(150L, 250L, 300L),
        MI = c(1, 0.8, 0.2),
        Direct = c(TRUE, TRUE, FALSE)
    )
    data$outliers_direct <- data$outliers[data$outliers$Direct, ]

    # GFF features with the IGR already added as if by .cpp_find_igrs_with_outliers().
    data$gff <- data.frame(
        start = c(1, 101, 201),
        end = c(100, 200, 300),
        Name = c(test_gff_feature_1, test_gff_igr, test_gff_feature_2)
    )
    .precompute_circular_plot_data(data)
    return(data)
}

test_that(".rescale_values maps values to the target range", {
    expect_equal(.rescale_values(values = c(2, 4, 6),
                                 target_min = 0.5,
                                 target_max = 1,
                                 source_min = 2,
                                 source_max = 6),
                 c(0.5, 0.75, 1))
    expect_equal(.rescale_values(rep(4, 3), 0.5, 1, 0, 10),
                 rep(0.7, 3))
})

test_that(".rescale_values fails with invalid ranges", {
    for (range in list(c(1, 1), c(2, 1), c(NA_real_, 1), c(0, Inf), c(-Inf, 1))) {
        expect_error(.rescale_values(0.5, 0.5, 1, range[1], range[2]),
                     test_invalid_source_range_error, fixed = TRUE)
        expect_error(.rescale_values(0.5, range[1], range[2], 0, 1),
                     test_invalid_target_range_error, fixed = TRUE)
    }
})

test_that(".precompute_circular_plot_data maps direct outliers to features and regions", {
    data <- test_create_circular_plot_data()

    expect_identical(data$gff$feature_region_ids, c(1L, 1L, 2L))
    expect_identical(data$outliers_direct$Pos_1_feature_row, c(1L, 1L))
    expect_identical(data$outliers_direct$Pos_2_feature_row, c(2L, 3L))
    expect_identical(data$outliers_direct$Pos_1_feature, c(test_gff_feature_1, test_gff_feature_1))
    expect_identical(data$outliers_direct$Pos_2_feature, c(test_gff_igr, test_gff_feature_2))
    expect_identical(data$outliers_direct$Pos_1_region, c(1L, 1L))
    expect_identical(data$outliers_direct$Pos_2_region, c(1L, 2L))
})

test_that(".precompute_circular_plot_data only links direct outlier pairs", {
    data <- test_create_circular_plot_data()
    feature_data <- test_get_vega_dataset(data$circular_plot_spec, "feature_data")$values
    position_data <- test_get_vega_dataset(data$circular_plot_spec, "position_data")$values
    region_links <- test_get_vega_dataset(data$circular_plot_spec, "region_links")$values

    expect_equal(feature_data$feature, c(test_gff_feature_1, test_gff_igr, test_gff_feature_2))
    expect_equal(feature_data$outlier_count, c(2, 1, 1))
    expect_equal(sort(position_data$position), c(50, 100, 150, 250))
    expect_equal(region_links$source, c(1, 1))
    expect_equal(region_links$target, c(1, 2))
})

test_that(".precompute_circular_plot_data weighs links using the full outlier MI range", {
    data <- test_create_circular_plot_data()
    position_data <- test_get_vega_dataset(data$circular_plot_spec, "position_data")$values
    position_links <- test_get_vega_dataset(data$circular_plot_spec, "position_links")$values
    region_links <- test_get_vega_dataset(data$circular_plot_spec, "region_links")$values

    # The direct link's MI 0.8 is 75 % of the full outlier MI range [0.2, 1].
    # Position data scales that to [0.5, 1], region links to [0.75, 1].
    expect_equal(position_data$weight[order(position_data$position)], c(1, 0.875, 1, 0.875))
    expect_equal(position_links$weight, c(1, 1, 0.875, 0.875))  # 0.875 = 0.5 + 75% * 0.5
    expect_equal(region_links$weight, c(1, 0.9375))  # 0.9375 = 0.75 + 75% * 0.25
})
