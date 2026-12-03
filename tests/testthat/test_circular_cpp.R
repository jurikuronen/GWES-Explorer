# Expected error messages.
test_circular_no_direct_outliers_error <- "Circular plot data must contain at least one direct outlier link."
test_circular_invalid_position_data_error <- "Position data values must be positive integers."
test_circular_duplicate_positions_error <- "Circular plot position data must contain each position only once."
test_circular_invalid_outlier_position_error <- "Outlier positions must be positive integers."
test_circular_invalid_region_id_error <- "Region IDs must be positive integers."
test_circular_invalid_feature_row_error <- "Feature rows must be positive integers."
test_circular_invalid_mi_error <- "MI values must be finite."
test_circular_missing_position_error <- "Every outlier position must be present in the circular plot position data."
test_circular_empty_position_links_error <- "Circular plot position links must contain at least one row."

# Create mock data for the tests to feed into the tested functions.
test_gff <- data.frame(
    start = c(1, 11, 21),
    end = c(10, 20, 30),
    feature_region_ids = c(1L, 1L, 2L)
)
test_outliers_direct <- data.frame(
    Pos_1 = c(2L, 12L, 2L, 4L),
    Pos_2 = c(22L, 14L, 12L, 24L),
    Pos_1_feature_row = c(1L, 2L, 1L, 1L),
    Pos_2_feature_row = c(3L, 2L, 2L, 3L),
    MI = c(0.9, 0.8, 0.8, 0.4)
)
test_outliers_direct$Pos_1_region <- test_gff$feature_region_ids[test_outliers_direct$Pos_1_feature_row]
test_outliers_direct$Pos_2_region <- test_gff$feature_region_ids[test_outliers_direct$Pos_2_feature_row]
test_position_data <- .create_position_data(test_outliers_direct, test_gff, region_count = 2)
test_position_links <- .cpp_create_bidirectional_position_links(test_outliers_direct, test_position_data)

test_that(".cpp_create_bidirectional_position_links creates two link rows for each direct outlier pair", {
    result <- .cpp_create_bidirectional_position_links(test_outliers_direct, test_position_data)

    expect_equal(nrow(result), 2 * nrow(test_outliers_direct))

    for (i in seq_len(nrow(test_outliers_direct))) {
        outlier <- test_outliers_direct[i, ]
        link_rows <- c(2 * i - 1, 2 * i)
        test_case_error <- paste(outlier$Pos_1, outlier$Pos_2, sep = "->")

        # Vega indices are 0-based.
        expect_identical(test_position_data$position[result$position_data_index_1[link_rows] + 1],
                         c(outlier$Pos_1, outlier$Pos_2), info = test_case_error)
        expect_identical(test_position_data$position[result$position_data_index_2[link_rows] + 1],
                         c(outlier$Pos_2, outlier$Pos_1), info = test_case_error)

        expect_identical(result$region_1[link_rows], c(outlier$Pos_1_region, outlier$Pos_2_region),
                         info = test_case_error)
        expect_identical(result$region_2[link_rows], c(outlier$Pos_2_region, outlier$Pos_1_region),
                         info = test_case_error)
        expect_identical(result$feature_row_1[link_rows], c(outlier$Pos_1_feature_row, outlier$Pos_2_feature_row),
                         info = test_case_error)
        expect_identical(result$feature_row_2[link_rows], c(outlier$Pos_2_feature_row, outlier$Pos_1_feature_row),
                         info = test_case_error)
        expect_identical(result$MI[link_rows], rep(outlier$MI, 2), info = test_case_error)
    }
})

test_that(".cpp_create_bidirectional_position_links fails without direct outliers", {
    expect_error(.cpp_create_bidirectional_position_links(test_outliers_direct[0, ], test_position_data),
                 test_circular_no_direct_outliers_error, fixed = TRUE)
})

test_that(".cpp_create_bidirectional_position_links fails with invalid position data", {
    positions <- test_position_data$position
    test_cases <- list(
        "zero position" = list(positions = c(positions, 0L), error = test_circular_invalid_position_data_error),
        "negative position" = list(positions = c(positions, -1L), error = test_circular_invalid_position_data_error),
        "NA position" = list(positions = c(positions, NA_integer_), error = test_circular_invalid_position_data_error),
        "duplicate position" = list(positions = c(positions, positions[1]),
                                    error = test_circular_duplicate_positions_error),
        "empty position data" = list(positions = integer(), error = test_circular_missing_position_error),
        "missing Pos_1" = list(positions = setdiff(positions, test_outliers_direct$Pos_1[1]),
                               error = test_circular_missing_position_error),
        "missing Pos_2" = list(positions = setdiff(positions, test_outliers_direct$Pos_2[1]),
                               error = test_circular_missing_position_error)
    )

    for (test_case in names(test_cases)) {
        position_data <- data.frame(position = test_cases[[test_case]]$positions)
        expect_error(.cpp_create_bidirectional_position_links(test_outliers_direct, position_data),
                     test_cases[[test_case]]$error, fixed = TRUE, info = test_case)
    }
})

test_that(".cpp_create_bidirectional_position_links fails with invalid outlier positions", {
    for (column in c("Pos_1", "Pos_2")) {
        for (value in c(0L, -1L, NA_integer_)) {
            outliers_direct <- test_outliers_direct
            outliers_direct[[column]][1] <- value
            expect_error(.cpp_create_bidirectional_position_links(outliers_direct, test_position_data),
                         test_circular_invalid_outlier_position_error, fixed = TRUE, info = paste(column, "=", value))
        }
    }
})

test_that(".cpp_create_bidirectional_position_links fails with invalid region IDs", {
    for (column in c("Pos_1_region", "Pos_2_region")) {
        for (value in c(0L, -1L, NA_integer_)) {
            outliers_direct <- test_outliers_direct
            outliers_direct[[column]][1] <- value
            expect_error(.cpp_create_bidirectional_position_links(outliers_direct, test_position_data),
                         test_circular_invalid_region_id_error, fixed = TRUE, info = paste(column, "=", value))
        }
    }
})

test_that(".cpp_create_bidirectional_position_links fails with invalid feature rows", {
    for (column in c("Pos_1_feature_row", "Pos_2_feature_row")) {
        for (value in c(0L, -1L, NA_integer_)) {
            outliers_direct <- test_outliers_direct
            outliers_direct[[column]][1] <- value
            expect_error(.cpp_create_bidirectional_position_links(outliers_direct, test_position_data),
                         test_circular_invalid_feature_row_error, fixed = TRUE, info = paste(column, "=", value))
        }
    }
})

test_that(".cpp_create_bidirectional_position_links fails with invalid MI values", {
    for (mi in c(NA_real_, NaN, Inf, -Inf)) {
        outliers_direct <- test_outliers_direct
        outliers_direct$MI[1] <- mi
        expect_error(.cpp_create_bidirectional_position_links(outliers_direct, test_position_data),
                     test_circular_invalid_mi_error, fixed = TRUE, info = paste("MI", mi))
    }
})

test_that(".cpp_sort_feature_links_for_tooltips sorts feature links", {
    # Sort all links by MI ascending, feature row descending, to check that .cpp_sort_feature_links_for_tooltips()
    # handles sorting and ties correctly.
    position_links <- test_position_links[order(test_position_links$MI, -test_position_links$feature_row_2), ]
    result <- .cpp_sort_feature_links_for_tooltips(position_links)

    expected_feature_links <- data.frame(
        feature_row_1 = c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L),
        feature_row_2 = c(3L, 3L, 2L, 1L, 2L, 2L, 1L, 1L),
        MI = c(0.9, 0.4, 0.8, 0.8, 0.8, 0.8, 0.9, 0.4)
    )
    expect_identical(result, expected_feature_links)
})

test_that(".cpp_sort_feature_links_for_tooltips fails without position links", {
    expect_error(.cpp_sort_feature_links_for_tooltips(test_position_links[0, ]),
                 test_circular_empty_position_links_error, fixed = TRUE)
})

test_that(".cpp_sort_feature_links_for_tooltips fails with invalid feature rows", {
    for (column in c("feature_row_1", "feature_row_2")) {
        for (value in c(0L, -1L, NA_integer_)) {
            position_links <- test_position_links
            position_links[[column]][1] <- value
            expect_error(.cpp_sort_feature_links_for_tooltips(position_links),
                         test_circular_invalid_feature_row_error, fixed = TRUE, info = paste(column, "=", value))
        }
    }
})

test_that(".cpp_sort_feature_links_for_tooltips fails with non-finite MI values", {
    for (mi in c(NA_real_, NaN, Inf, -Inf)) {
        position_links <- test_position_links
        position_links$MI[1] <- mi
        expect_error(.cpp_sort_feature_links_for_tooltips(position_links),
                     test_circular_invalid_mi_error, fixed = TRUE, info = paste("MI", mi))
    }
})
