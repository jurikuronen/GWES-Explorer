# Expected error messages.
test_gff_missing_attributes_error <- "GFF3 attributes must not contain missing values."
test_igr_no_features_error <- "GFF3 data must contain at least one feature."
test_gff_feature_column_length_mismatch_error <- "GFF3 start and end columns must have equal lengths."
test_gff_invalid_region_error <- "The GFF3 region must contain a valid start and end."
test_gff_invalid_feature_range_error <- "A GFF3 feature start must not be after its end."
test_gff_feature_outside_region_error <- "GFF3 features must be within the GFF3 region."
test_gff_unsorted_features_error <- "GFF3 features must be sorted by start position."
test_gff_no_feature_rows_error <- "Feature data must contain at least one row."
test_gff_unequal_feature_columns_error <- "Feature start and end columns must have equal lengths."
test_gff_outlier_outside_features_error <- "Outlier position is not within a GFF3 feature."

# Verifies the coordinates and names of the returned IGRs.
test_verify_igr_data <- function(result, starts, ends, igr_names, info = NULL) {
    result <- result[order(result$start), ]
    testthat::expect_equal(result$start, starts, info = info)
    testthat::expect_equal(result$end, ends, info = info)
    testthat::expect_identical(as.character(result$Name), igr_names, info = info)
}

test_that(".cpp_get_gff_name_from_attributes extracts Name attributes", {
    attributes <- c(
        "Name=test1;ID=gene1",
        "ID=gene2;Name=test2;Note=x",
        "ID=gene3;Note=x;Name=test3",
        "ID=gene4;OtherName=testx;Name=test4",
        "ID=gene5;OtherName=testx;AnotherName=testy;Name=test5",
        "ID=gene6;OtherName=testx"
    )

    result <- .cpp_get_gff_name_from_attributes(attributes)

    expect_identical(as.character(result), c("test1", "test2", "test3", "test4", "test5", ""))
})

test_that(".cpp_get_gff_name_from_attributes handles empty input", {
    result <- .cpp_get_gff_name_from_attributes(character())

    expect_identical(as.character(result), character())
})

test_that(".cpp_get_gff_name_from_attributes fails with missing attributes", {
    expect_error(
        .cpp_get_gff_name_from_attributes(c("Name=test1", NA_character_)),
        test_gff_missing_attributes_error,
        fixed = TRUE
    )
})

# Regression test for a bug that caused false IGRs to be created when only the preceding feature's end position was
# considered to determine IGRs, which failed when the previous feature's end overlapped another feature.
test_that(".cpp_find_igrs_with_outliers handles overlapping features", {
    result <- .cpp_find_igrs_with_outliers(
        feature_start_positions = c(1, 10, 40),
        feature_end_positions = c(30, 20, 100),
        outliers_direct = data.frame(Pos_1 = 25, Pos_2 = 50),
        region_ranges = c(1, 100)
    )

    expect_equal(nrow(result), 0)
})

# Regression test for a bug that created two IGRs around the circular coordinate origin.
test_that(".cpp_find_igrs_with_outliers handles an IGR wrapping around origin", {
    test_region_start <- 1
    test_region_end <- 100
    test_feature_start <- 30
    test_feature_end <- 50

    outliers_direct <- data.frame(
        Pos_1 = c(test_region_start, test_feature_start - 1, test_feature_end, test_feature_end),
        Pos_2 = c(test_feature_start, test_feature_start, test_feature_end + 1, test_region_end)
    )

    result <- .cpp_find_igrs_with_outliers(
        feature_start_positions = test_feature_start,
        feature_end_positions = test_feature_end,
        outliers_direct = outliers_direct,
        region_ranges = c(test_region_start, test_region_end)
    )

    test_verify_igr_data(
        result,
        starts = c(test_region_start, test_feature_end + 1),
        ends = c(test_feature_start - 1, test_region_end),
        igr_names = c("IGR_origin", "IGR_origin")
    )
})

test_that(".cpp_find_igrs_with_outliers handles feature boundaries", {
    test_region_start <- 1
    test_region_end <- 100
    test_feature1_start <- 30
    test_feature1_end <- 50
    test_feature2_start <- 70
    test_feature2_end <- 90

    test_positions = c(test_feature1_start, test_feature1_start + 1, test_feature2_start, test_feature2_start + 1,
                       test_feature1_end, test_feature1_end - 1, test_feature2_end, test_feature2_end - 1)

    # Create all possible combinations from the positions above.
    outliers_direct <- expand.grid(Pos_1 = test_positions, Pos_2 = test_positions)

    result <- .cpp_find_igrs_with_outliers(
        feature_start_positions = c(test_feature1_start, test_feature2_start),
        feature_end_positions = c(test_feature1_end, test_feature2_end),
        outliers_direct = outliers_direct,
        region_ranges = c(test_region_start, test_region_end)
    )

    expect_equal(nrow(result), 0)
})

test_that(".cpp_find_igrs_with_outliers handles region boundaries", {
    test_region_start <- 1
    test_region_end <- 10000
    test_feature_start <- 4000
    test_feature_end <- 6000

    # Check with feature at region start.
    result1 <- .cpp_find_igrs_with_outliers(
        feature_start_positions = c(test_region_start, test_feature_start),
        feature_end_positions = c(test_region_start + 1, test_feature_end),
        outliers_direct = data.frame(Pos_1 = test_region_start + 2, Pos_2 = test_feature_end + 1),
        region_ranges = c(test_region_start, test_region_end)
    )
    test_verify_igr_data(result1, c(test_region_start + 2, test_feature_end + 1),
                         c(test_feature_start - 1, test_region_end), c("IGR_2k", "IGR_origin"))

    # Check with feature at region end.
    result2 <- .cpp_find_igrs_with_outliers(
        feature_start_positions = c(test_feature_start, test_region_end - 1),
        feature_end_positions = c(test_feature_end, test_region_end),
        outliers_direct = data.frame(Pos_1 = test_feature_start - 1, Pos_2 = test_region_end - 2),
        region_ranges = c(test_region_start, test_region_end)
    )
    test_verify_igr_data(result2, c(test_region_start, test_feature_end + 1),
                         c(test_feature_start - 1, test_region_end - 2), c("IGR_origin", "IGR_7k"))
})

test_that(".cpp_find_igrs_with_outliers names IGRs from range midpoints", {
    test_region_start <- 1
    test_region_end <- 3000

    # Index i takes values for one test case.
    test_feature1_end <- c(997, 997, 998, 998, 999, 1997, 1998, 1999)
    test_feature2_start <- c(1001, 1002, 1002, 1003, 1003, 2001, 2002, 2003)
    test_outlier <- c(1000, 998, 999, 1002, 1002, 2000, 1999, 2002)
    expected_name <- c("IGR_0k", "IGR_0k", "IGR_1k", "IGR_1k", "IGR_1k", "IGR_1k", "IGR_2k", "IGR_2k")

    for (i in seq_along(test_feature1_end)) {
        result <- .cpp_find_igrs_with_outliers(
            feature_start_positions = c(1, test_feature2_start[i]),
            feature_end_positions = c(test_feature1_end[i], test_region_end),
            outliers_direct = data.frame(Pos_1 = test_outlier[i], Pos_2 = test_region_end),
            region_ranges = c(test_region_start, test_region_end)
        )

        test_case_error <- paste0("IGR [", test_feature1_end[i] + 1, ", ", test_feature2_start[i] - 1, "]")
        test_verify_igr_data(result, test_feature1_end[i] + 1, test_feature2_start[i] - 1,
                             expected_name[i], info = test_case_error)
    }
})

test_that(".cpp_find_igrs_with_outliers handles empty outliers", {
    result <- .cpp_find_igrs_with_outliers(
        feature_start_positions = 1,
        feature_end_positions = 2,
        outliers_direct = data.frame(Pos_1 = numeric(), Pos_2 = numeric()),
        region_ranges = c(1, 100)
    )

    expect_named(result, c("start", "end", "Name"))
    expect_equal(nrow(result), 0)
})

test_that(".cpp_find_igrs_with_outliers fails with invalid GFF3 data", {
    outliers <- data.frame(Pos_1 = numeric(), Pos_2 = numeric())
    test_region_ranges = c(1, 100)
    test_cases <- list(
        "no features" = list(starts = numeric(), ends = numeric(), region = test_region_ranges,
                             expected_error = test_igr_no_features_error),
        "missing feature end" = list(starts = c(1, 20), ends = 10, region = test_region_ranges,
                                     expected_error = test_gff_feature_column_length_mismatch_error),
        "invalid feature end" = list(starts = 20, ends = 10, region = test_region_ranges,
                                     expected_error = test_gff_invalid_feature_range_error),
        "feature before region start" = list(starts = 0, ends = 10, region = test_region_ranges,
                                             expected_error = test_gff_feature_outside_region_error),
        "feature after region end" = list(starts = 90, ends = 101, region = test_region_ranges,
                                          expected_error = test_gff_feature_outside_region_error),
        "unsorted features" = list(starts = c(20, 10), ends = c(30, 15), region = test_region_ranges,
                                   expected_error = test_gff_unsorted_features_error),
        "missing region end" = list(starts = 1, ends = 10, region = 1, expected_error = test_gff_invalid_region_error),
        "more than two region coordinates" = list(starts = 1, ends = 10, region = c(test_region_ranges, 200),
                                                  expected_error = test_gff_invalid_region_error),
        "invalid region start" = list(starts = 1, ends = 10, region = c(0, 100),
                                      expected_error = test_gff_invalid_region_error),
        "invalid region end" = list(starts = 1, ends = 10, region = rev(test_region_ranges),
                                    expected_error = test_gff_invalid_region_error)
    )

    for (test_case in names(test_cases)) {
        expect_error(.cpp_find_igrs_with_outliers(
            feature_start_positions = test_cases[[test_case]]$starts,
            feature_end_positions = test_cases[[test_case]]$ends,
            outliers_direct = outliers,
            region_ranges = test_cases[[test_case]]$region
        ), test_cases[[test_case]]$expected_error, fixed = TRUE, info = test_case)
    }
})

test_that(".cpp_find_igrs_with_outliers handles one-position IGRs", {
    result <- .cpp_find_igrs_with_outliers(
        feature_start_positions = c(1, 12),
        feature_end_positions = c(10, 100),
        outliers_direct = data.frame(Pos_1 = 11, Pos_2 = 50),
        region_ranges = c(1, 100)
    )

    test_verify_igr_data(result, 11, 11, "IGR_0k")
})

test_that(".cpp_find_outlier_feature_rows handles overlapping features", {
    result <- .cpp_find_outlier_feature_rows(
        feature_start_positions = c(1, 3, 5, 6),
        feature_end_positions = c(11, 9, 8, 7),
        outlier_positions_1 = c(8, 9, 11),
        outlier_positions_2 = c(6, 4, 10)
    )

    expect_identical(result$position_1_feature_row, c(3L, 2L, 1L))
    expect_identical(result$position_2_feature_row, c(4L, 2L, 1L))
})

test_that(".cpp_find_outlier_feature_rows handles feature boundaries", {
    result <- .cpp_find_outlier_feature_rows(
        feature_start_positions = c(1, 3),
        feature_end_positions = c(2, 4),
        outlier_positions_1 = c(1, 2),
        outlier_positions_2 = c(3, 4)
    )

    expect_identical(result$position_1_feature_row, c(1L, 1L))
    expect_identical(result$position_2_feature_row, c(2L, 2L))
})

test_that(".cpp_find_outlier_feature_rows handles empty outliers", {
    result <- .cpp_find_outlier_feature_rows(
        feature_start_positions = 1,
        feature_end_positions = 100,
        outlier_positions_1 = numeric(),
        outlier_positions_2 = numeric()
    )

    expect_named(result, c("position_1_feature_row", "position_2_feature_row"))
    expect_equal(nrow(result), 0)
    expect_identical(result$position_1_feature_row, integer())
    expect_identical(result$position_2_feature_row, integer())
})

test_that(".cpp_find_outlier_feature_rows fails with invalid feature data", {
    # No features.
    expect_error(
        .cpp_find_outlier_feature_rows(numeric(), numeric(), 1, 2),
        test_gff_no_feature_rows_error,
        fixed = TRUE
    )

    # Missing feature end.
    expect_error(
        .cpp_find_outlier_feature_rows(c(1, 3), 2, 1, 2),
        test_gff_unequal_feature_columns_error,
        fixed = TRUE
    )
})

test_that(".cpp_find_outlier_feature_rows fails with invalid outliers", {
    feature_starts <- c(10, 30)
    feature_ends <- c(20, 40)

    # First position before the features.
    expect_error(
        .cpp_find_outlier_feature_rows(feature_starts, feature_ends, 5, 15),
        test_gff_outlier_outside_features_error,
        fixed = TRUE
    )

    # First position between features.
    expect_error(
        .cpp_find_outlier_feature_rows(feature_starts, feature_ends, 25, 35),
        test_gff_outlier_outside_features_error,
        fixed = TRUE
    )

    # Second position after the features.
    expect_error(
        .cpp_find_outlier_feature_rows(feature_starts, feature_ends, 15, 45),
        test_gff_outlier_outside_features_error,
        fixed = TRUE
    )

    # Second position between features.
    expect_error(
        .cpp_find_outlier_feature_rows(feature_starts, feature_ends, 15, 25),
        test_gff_outlier_outside_features_error,
        fixed = TRUE
    )
})
