test_feature_data <- data.frame(
    feature_row = 1:4,
    start = c(1, 101, 201, 301),
    end = c(100, 200, 300, 400),
    feature = c("feature_1", "feature_2", "feature_3", "feature_4")
)
test_position_links <- data.frame(
    feature_row_1 = c(1L, 2L, 1L, 3L, 1L, 2L, 1L, 1L, 1L, 1L),
    feature_row_2 = c(2L, 1L, 3L, 1L, 2L, 1L, 1L, 1L, 1L, 1L),
    MI = c(0.8, 0.8, 0.9, 0.9, 0.4, 0.4, 0.9, 0.9, 0.4, 0.4)
)

test_that(".add_link_info_to_feature_data lists linked features", {
    result <- .add_link_info_to_feature_data(test_feature_data, test_position_links)

    expect_identical(result$features_linked_to[[1]],
                     c("Linked to:", "feature_3 (201-300)", "0.9", "feature_2 (101-200)", "0.8", "0.4"))
    expect_identical(result$features_linked_to[[2]], c("Linked to:", "feature_1 (1-100)", "0.8", "0.4"))
    expect_identical(result$features_linked_to[[3]], c("Linked to:", "feature_1 (1-100)", "0.9"))

    expect_null(result$features_linked_to[[4]])
    expect_identical(result$linked_feature_count, c(2L, 1L, 1L, 0L))
    expect_identical(result$features_linked_to_line_count, c(6L, 4L, 3L, 0L))
})

# Regression test for a bug where both directions of a self-link were counted separately.
test_that(".add_link_info_to_feature_data counts self-links correctly", {
    result <- .add_link_info_to_feature_data(test_feature_data, test_position_links)

    expect_identical(result$self_link_count, c(2L, 0L, 0L, 0L))
    expect_identical(result$outlier_count, c(5L, 2L, 1L, 0L))
})
