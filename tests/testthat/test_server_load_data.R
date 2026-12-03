source("../test_helpers.R", local = TRUE)

test_expected_outlier_columns <- c("Pos_1", "Pos_2", "Distance", "Direct", "MI")
test_expected_gff_columns <- c("start", "end", "Name")
test_region_group_count <- 12       # Fixed .settings$circular_plot_region_group_count value.
test_regions_per_group_count <- 10  # Fixed .settings$circular_plot_regions_per_group_count value.
test_region_count <- test_region_group_count * test_regions_per_group_count
test_data_fields <- c("outliers", "outliers_direct", "tree", "msa", "phenotype", "gff", "circular_plot_spec")
test_data_labels <- c("Outliers", "Tree file", "FASTA file", "Loci file", "Phenotype data file", "GFF3 file")
test_mock_data <- list(
    outliers = "mock",
    outliers_direct = "mock",
    tree = "mock",
    msa = "mock",
    phenotype = "mock",
    gff = "mock",
    circular_plot_spec = "mock"
)

# Expected error messages.
test_outliers_read_failure_error <- "Failed to read outliers file."
test_outliers_too_few_direct_links_error <- "Outliers file must contain at least two direct outlier links."
test_outliers_missing_values_error <- "Required outlier columns must not contain missing values (NA)."
test_outliers_negative_position_error <- "Outlier positions must be non-negative."
test_outliers_invalid_mi_error <- "Outlier MI values must be between 0 and 1."
test_outliers_missing_file_error <- "Outliers file must be provided."
test_tree_read_failure_error <- "Failed to read tree file."
test_tree_multiple_trees_error <- "Tree file must contain a single phylogenetic tree."
test_tree_unknown_format_error <- "Unknown format for tree file: file must end in .nex or .nwk."
test_tree_missing_files_error <- "Tree plot requires all three files: tree, FASTA and loci."
test_fasta_invalid_sequence_lengths_error <- "FASTA sequences must have the same length."
test_loci_read_failure_error <- "Failed to read loci file."
test_loci_invalid_position_error <- "Loci must contain non-negative positions."
test_loci_position_order_error <- "Loci must contain positions in increasing order."
test_loci_invalid_loci_count_error <- "Number of SNP loci does not match FASTA sequence length."
test_phenotype_read_failure_error <- "Failed to read phenotype data file."
test_phenotype_no_data_error <- "Phenotype file contains no data."
test_gff_invalid_regions_error <- "Failed to determine GFF3 region."
test_gff_no_features_error <- "GFF3 file contains no 'gene' or 'CDS' features."
test_gff_no_data_error <- "GFF3 file contains no data."
test_gff_invalid_start_position_error <- "GFF3 region must start at position 1."
test_gff_invalid_region_span_error <- "GFF3 region must span at least"
test_gff_multiple_regions_error <- "Only one GFF3 region is supported."
test_gff_conflicting_ranges_error <- "GFF3 region row and ##sequence-region pragma must have the same range."
test_gff_feature_preparation_error <- "Failed to prepare GFF3 features."
test_circular_plot_preparation_error <- "Failed to prepare circular plot."
test_circular_plot_invalid_mi_range_error <- "Source range must have finite limits with source_min &lt; source_max."

# Creates a temporary file with the given lines.
test_create_file <- function(name, lines) {
    path <- withr::local_tempfile(.local_envir = parent.frame())
    writeLines(lines, path)
    data.frame(datapath = path, name = name)
}

# Test helper to read outliers from a file with the given lines that is expected to succeed.
test_read_outliers <- function(lines) {
    data <- new.env(parent = emptyenv())
    file <- test_create_file("test.outliers", lines)
    result <- .read_outliers(data, file)
    testthat::expect_identical(result$status, .STATUS_SUCCESS)
    data
}

# Verifies that outlier data was read correctly.
test_verify_outliers_data <- function(data, pos_1, pos_2, distance, direct, mi, mi_wogaps = NULL) {
    outlier_columns <- test_expected_outlier_columns
    if (!is.null(mi_wogaps)) {
        outlier_columns <- c(outlier_columns, "MI_wogaps")
        testthat::expect_equal(data$outliers$MI_wogaps, mi_wogaps)
    }
    testthat::expect_identical(names(data$outliers), outlier_columns)
    testthat::expect_identical(data$outliers$Pos_1, pos_1)
    testthat::expect_identical(data$outliers$Pos_2, pos_2)
    testthat::expect_identical(data$outliers$Distance, distance)
    testthat::expect_identical(data$outliers$Direct, direct)
    testthat::expect_equal(data$outliers$MI, mi)
    testthat::expect_identical(data$outliers_direct, data$outliers[direct, ])
}

# Verifies that tree data was read correctly.
test_verify_tree_data <- function(data, tip_labels, parent_nodes, child_nodes, branch_lengths) {
    testthat::expect_s3_class(data$tree, "phylo")
    testthat::expect_identical(data$tree$tip.label, tip_labels)
    testthat::expect_equal(data$tree$edge[, 1], parent_nodes)
    testthat::expect_equal(data$tree$edge[, 2], child_nodes)
    testthat::expect_equal(data$tree$edge.length, branch_lengths)
}

# Verifies that GFF data was read correctly.
test_verify_gff_data <- function(data, starts, ends, feature_names) {
    testthat::expect_identical(names(data$gff), test_expected_gff_columns)
    testthat::expect_equal(data$gff$start, starts)
    testthat::expect_equal(data$gff$end, ends)
    testthat::expect_identical(as.character(data$gff$Name), feature_names)
}

test_that(".has_outliers_header detects headers", {
    test_file_contents <- c(
        "a b c d e" = TRUE,
        "1 Pos_2 Distance Direct MI" = TRUE,
        "1 2 3" = FALSE,
        "1 2 3 1 0.5" = FALSE,
        "TRUE 1 2 0.5 1e-1" = FALSE,
        "1e-1 TRUE 1 2 0.5" = FALSE,
        "0.5 1e-1 TRUE 1 2" = FALSE,
        "2 0.5 1e-1 TRUE 1" = FALSE,
        "1 2 0.5 1e-1 TRUE" = FALSE
    )

    for (file_content in names(test_file_contents)) {
        file <- test_create_file("test.outliers", file_content)
        expect_identical(.has_outliers_header(file$datapath), test_file_contents[[file_content]], info = file_content)
    }
})

test_that(".read_outliers reads typical data", {
    data <- test_read_outliers(c(
        "1 2 3 1 1.0",
        "4 5 6 1 1.0",
        "7 8 9 0 1.0",
        # Zero positions are accepted.
        "0 1 2 1 1.0",
        "1 0 2 1 0.0"
    ))

    test_verify_outliers_data(data,
                             c(1L, 4L, 7L, 0L, 1L),
                             c(2L, 5L, 8L, 1L, 0L),
                             c(3L, 6L, 9L, 2L, 2L),
                             c(TRUE, TRUE, FALSE, TRUE, TRUE),
                             c(1.0, 1.0, 1.0, 1.0, 0.0))
})

test_that(".read_outliers ignores header", {
    data <- test_read_outliers(c(
        "a b c d e",
        "1 2 3 1 1.0",
        "4 5 6 1 1.0"
    ))

    test_verify_outliers_data(data, c(1L, 4L), c(2L, 5L), c(3L, 6L), c(TRUE, TRUE), c(1.0, 1.0))
})

test_that(".read_outliers reads logical notation data", {
    data <- test_read_outliers(c(
        "1 2 3 TRUE 1.0",
        "4 5 6 T 1.0",
        "3 2 1 FALSE 1.0",
        "6 5 4 F 1.0"
    ))

    test_verify_outliers_data(data,
                             c(1L, 4L, 3L, 6L),
                             c(2L, 5L, 2L, 5L),
                             c(3L, 6L, 1L, 4L),
                             c(TRUE, TRUE, FALSE, FALSE),
                             c(1.0, 1.0, 1.0, 1.0))
})

test_that(".read_outliers reads scientific notation data", {
    data <- test_read_outliers(c(
        "6 5 4 1 5e-1",
        "1 2 3 1 5E-1"
    ))

    test_verify_outliers_data(data, c(6L, 1L), c(5L, 2L), c(4L, 3L), c(TRUE, TRUE), c(0.5, 0.5))
})

test_that(".read_outliers fails without data", {
    data <- new.env(parent = emptyenv())

    # Header only.
    testfile1 <- test_create_file("test.outliers", "Pos_1 Pos_2 Distance Direct MI")

    # Suppress expected warning about column types and names for R 4.0.0 version's readr.
    result1 <- suppressWarnings(.read_outliers(data, testfile1))

    expect_identical(result1$status, .STATUS_FAILURE)
    expect_identical(as.character(result1$status_msg), test_outliers_too_few_direct_links_error)
    expect_null(data$outliers)

    # Empty file.
    testfile2 <- test_create_file("test.outliers", character())
    result2 <- suppressWarnings(.read_outliers(data, testfile2))

    expect_identical(result2$status, .STATUS_FAILURE)
    expect_true(startsWith(as.character(result2$status_msg), test_outliers_read_failure_error))
    expect_null(data$outliers)
})

test_that(".read_outliers fails without at least two direct outliers", {
    test_cases <- list(
        "no direct links" = c("1 2 3 0 1.0", "4 5 6 0 1.0"),
        "one direct link" = c("1 2 3 1 1.0", "4 5 6 0 1.0")
    )

    for (test_case in names(test_cases)) {
        data <- new.env(parent = emptyenv())
        testfile <- test_create_file("test.outliers", test_cases[[test_case]])
        result <- .read_outliers(data, testfile)

        expect_identical(result$status, .STATUS_FAILURE, info = test_case)
        expect_identical(as.character(result$status_msg), test_outliers_too_few_direct_links_error, info = test_case)
        expect_null(data$outliers, info = test_case)
        expect_null(data$outliers_direct, info = test_case)
    }
})

test_that(".read_outliers sorts outliers by MI descending", {
    data <- test_read_outliers(c(
        "1 2 3 0 0.6",
        "4 5 6 1 0.3",
        "7 8 9 0 0.9",
        "10 11 12 1 0.8",
        "13 14 15 1 0.5"
    ))

    test_verify_outliers_data(data,
                              c(7L, 10L, 1L, 13L, 4L),
                              c(8L, 11L, 2L, 14L, 5L),
                              c(9L, 12L, 3L, 15L, 6L),
                              c(FALSE, TRUE, FALSE, TRUE, TRUE),
                              c(0.9, 0.8, 0.6, 0.5, 0.3))
})

test_that(".read_outliers reads optional MI_wogaps column", {
    data <- test_read_outliers(c("1 2 3 1 0.5 0.4", "3 2 1 1 0.8 0.6"))

    test_verify_outliers_data(data, c(3L, 1L), c(2L, 2L), c(1L, 3L), c(TRUE, TRUE), c(0.8, 0.5), c(0.6, 0.4))
})

test_that(".read_outliers reads additional columns", {
    data <- test_read_outliers(c(
        "1 2 3 1 1.0 1.0 a b 5 6",
        "4 5 6 1 1.0 1.0 c d 7 8"
    ))

    test_verify_outliers_data(data, c(1L, 4L), c(2L, 5L), c(3L, 6L), c(TRUE, TRUE), c(1.0, 1.0), c(1.0, 1.0))
})

test_that(".read_outliers fails with invalid data", {
    # Some cases require a valid row first to prevent the invalid row being treated as a header.
    valid_row <- "1 2 3 1 1.0"

    test_file_contents <- list(
        "1",
        "1 2",
        "1 2 3",
        "1 2 3 1",
        c(valid_row, "1.5 2 3 1 1.0"),
        c(valid_row, "1 TRUE 3 1 1.0"),
        c(valid_row, "1 2 3.5 1 1.0"),
        c(valid_row, "1 2 3 2 1.0"),
        c(valid_row, "1 2 3 1 string"),
        c(paste(valid_row, "1.0"), "1 2 3 1 1.0 string"),
        # -2147483648 is a reserved value R maps to NA_integer_
        c(valid_row, "-2147483648 1 2 1 1.0"),
        # -9223372036854775808 is outside R's integer range.
        c(valid_row, "1 -9223372036854775808 2 1 1.0")
    )

    for (file_content in test_file_contents) {
        data <- new.env(parent = emptyenv())
        testfile <- test_create_file("test.outliers", file_content)
        result <- suppressWarnings(.read_outliers(data, testfile))

        test_case_error <- paste(file_content, collapse = "\n")
        expect_identical(result$status, .STATUS_FAILURE, info = test_case_error)
        expect_match(as.character(result$status_msg),
                     test_outliers_read_failure_error,
                     fixed = TRUE,
                     info = test_case_error)
        expect_null(data$outliers, info = test_case_error)
    }
})

test_that(".read_outliers fails with missing required values", {
    data <- new.env(parent = emptyenv())

    valid_row <- "1 2 3 1 1.0 1.0"

    for (input in c("NA", "")) {
        # R 4.0.0 version's readr reports empty fields as parsing failures before the NA check.
        expected_message <- test_outliers_read_failure_error
        if (input == "NA") {
            expected_message <- test_outliers_missing_values_error
        }

        for (column in seq_len(5L)) {
            fields <- c("1", "2", "3", "1", "1.0", "1.0")
            fields[column] <- input

            file <- test_create_file("test.outliers", c(valid_row, paste(fields, collapse = " ")))
            result <- suppressWarnings(.read_outliers(data, file))

            test_case_error <- paste(input, column)
            expect_identical(result$status, .STATUS_FAILURE, info = test_case_error)
            expect_match(as.character(result$status_msg), expected_message, fixed = TRUE, info = test_case_error)
            expect_null(data$outliers, info = test_case_error)
        }
    }
})

test_that(".read_outliers fails with negative positions", {
    valid_rows <- c("1 2 3 1 1.0", "4 5 6 1 1.0")

    test_file_contents <- list(
        "-1 1 2 1 1.0",
        "1 -1 2 1 1.0",
        "-2147483647 1 2 0 1.0"
    )

    for (file_content in test_file_contents) {
        data <- new.env(parent = emptyenv())
        testfile <- test_create_file("test.outliers", c(valid_rows, file_content))
        result <- .read_outliers(data, testfile)

        expect_identical(result$status, .STATUS_FAILURE, info = file_content)
        expect_match(as.character(result$status_msg),
                     test_outliers_negative_position_error,
                     fixed = TRUE,
                     info = file_content)
        expect_null(data$outliers, info = file_content)
    }
})

test_that(".read_outliers fails with MI outside [0, 1]", {
    valid_rows <- c("1 2 3 1 1.0", "4 5 6 1 1.0")

    test_file_contents <- list(
        "1 2 3 1 -0.01",
        "4 5 6 0 1.01",
        "1 2 3 1 -1e-300",
        "4 5 6 0 1e300"
    )

    for (file_content in test_file_contents) {
        data <- new.env(parent = emptyenv())
        testfile <- test_create_file("test.outliers", c(valid_rows, file_content))
        result <- .read_outliers(data, testfile)

        expect_identical(result$status, .STATUS_FAILURE, info = file_content)
        expect_match(as.character(result$status_msg),
                     test_outliers_invalid_mi_error,
                     fixed = TRUE,
                     info = file_content)
        expect_null(data$outliers, info = file_content)
    }
})

test_that(".read_tree detects tree format from the file", {
    trees <- list(
        "Newick" = test_create_file("tree.nwk", "(A:1,B:2);"),
        "Nexus" = test_create_file("tree.nex", c("#NEXUS", "Begin trees;", "Tree tree_1 = (A:1,B:2);", "End;"))
    )

    for (tree_name in names(trees)) {
        data <- new.env(parent = emptyenv())
        result <- .read_tree(data, trees[[tree_name]])

        expect_identical(result$status, .STATUS_SUCCESS, info = tree_name)
        test_verify_tree_data(data, c("A", "B"), c(3, 3), c(1, 2), c(1, 2))
    }
})

test_that(".read_tree fails with multiple trees", {
    trees <- list(
        "Newick" = test_create_file("tree.nwk", c("(A:1,B:1);", "(A:2,B:2);")),
        "Nexus" = test_create_file("tree.nex", c("#NEXUS",
                                                 "Begin trees;",
                                                 "Tree tree_1 = (A:1,B:1);",
                                                 "Tree tree_2 = (A:2,B:2);",
                                                 "End;"))
    )

    for (tree_name in names(trees)) {
        data <- new.env(parent = emptyenv())
        result <- .read_tree(data, trees[[tree_name]])

        expect_identical(result$status, .STATUS_FAILURE, info = tree_name)
        expect_identical(as.character(result$status_msg), test_tree_multiple_trees_error, info = tree_name)
        expect_null(data$tree, info = tree_name)
    }
})

test_that(".read_tree fails on not nex or nwk files", {
    data <- new.env(parent = emptyenv())
    file <- test_create_file("tree.txt", character())

    result <- .read_tree(data, file)

    expect_identical(result$status, .STATUS_FAILURE)
    expect_identical(as.character(result$status_msg), test_tree_unknown_format_error)
})

test_that(".read_tree fails without data", {
    trees <- list(
        "Newick" = test_create_file("tree.nwk", character()),
        "Nexus" = test_create_file("tree.nex", character())
    )

    for (tree_name in names(trees)) {
        data <- new.env(parent = emptyenv())
        result <- suppressWarnings(.read_tree(data, trees[[tree_name]]))

        expect_identical(result$status, .STATUS_FAILURE, info = tree_name)
        expect_match(as.character(result$status_msg), test_tree_read_failure_error, fixed = TRUE, info = tree_name)
        expect_null(data$tree, info = tree_name)
    }
})

test_that(".read_tree fails with invalid data", {
    trees <- list(
        "Newick" = test_create_file("tree.nwk", "((A:1,B:2);"),
        "Nexus" = test_create_file("tree.nex", "asd")
    )

    for (tree_name in names(trees)) {
        data <- new.env(parent = emptyenv())
        result <- suppressWarnings(.read_tree(data, trees[[tree_name]]))

        expect_identical(result$status, .STATUS_FAILURE, info = tree_name)
        expect_match(as.character(result$status_msg), test_tree_read_failure_error, fixed = TRUE, info = tree_name)
        expect_null(data$tree, info = tree_name)
    }
})

# treeio/ape keeps quotation marks in the read data, this test checks that those are removed.
test_that(".read_tree removes enclosing quotes", {
    file <- test_create_file("tree.nwk", "(A:1,'B':1,\"C\":1);")
    data <- new.env(parent = emptyenv())

    result <- .read_tree(data, file)

    expect_identical(result$status, .STATUS_SUCCESS)
    test_verify_tree_data(data, c("A", "B", "C"), c(4, 4, 4), c(1, 2, 3), c(1, 1, 1))
})

# Tree estimation sometimes produces negative lengths, which causes issues with ggtree. This test checks that those
# are handled correctly by setting them to zero.
test_that(".read_tree replaces negative branch lengths with zero", {
    file <- test_create_file("tree.nwk", "(A:-1,B:2);")
    data <- new.env(parent = emptyenv())

    result <- .read_tree(data, file)

    expect_identical(result$status, .STATUS_SUCCESS)
    test_verify_tree_data(data, c("A", "B"), c(3, 3), c(1, 2), c(0, 2))
})

test_that(".read_msa reads typical data", {
    data <- new.env(parent = emptyenv())
    fasta_file <- test_create_file("test.fasta", c(">A", "acg", ">B", "tgc"))
    loci_file <- test_create_file("test.loci", c("0", "1", "2"))

    result <- .read_msa(data, fasta_file, loci_file)

    expect_identical(result$status, .STATUS_SUCCESS)
    expect_identical(data$msa, matrix(
        c("A", "C", "G", "T", "G", "C"),
        nrow = 2, byrow = TRUE,
        dimnames = list(c("A", "B"), c("0", "1", "2"))
    ))
})

test_that(".read_msa fails with empty sequences or loci", {
    fasta_file <- test_create_file("test.fasta", c(">A", "acg", ">B", "tgc"))
    loci_file <- test_create_file("test.loci", c("1", "2", "3"))
    empty_fasta_file <- test_create_file("test.fasta", character())
    empty_loci_file <- test_create_file("test.loci", character())
    headers_only_fasta_file <- test_create_file("test.fasta", c(">A", ">B"))

    test_cases <- list(
        "empty FASTA file" = list(fasta = empty_fasta_file, loci = loci_file),
        "empty loci file" = list(fasta = fasta_file, loci = empty_loci_file),
        "both files empty" = list(fasta = empty_fasta_file, loci = empty_loci_file),
        "FASTA headers only" = list(fasta = headers_only_fasta_file, loci = loci_file)
    )

    for (test_case in names(test_cases)) {
        data <- new.env(parent = emptyenv())
        result <- suppressWarnings(.read_msa(data, test_cases[[test_case]]$fasta, test_cases[[test_case]]$loci))

        expect_identical(result$status, .STATUS_FAILURE, info = test_case)
        expect_null(data$msa, info = test_case)
    }
})

test_that(".read_msa fails with unequal sequence lengths", {
    data <- new.env(parent = emptyenv())
    fasta_file <- test_create_file("test.fasta", c(">A", "acg", ">B", "tg"))
    loci_file <- test_create_file("test.loci", c("1", "2", "3"))

    result <- .read_msa(data, fasta_file, loci_file)

    expect_identical(result$status, .STATUS_FAILURE)
    expect_identical(as.character(result$status_msg), test_fasta_invalid_sequence_lengths_error)
    expect_null(data$msa)
})

test_that(".read_msa fails with invalid SNP positions", {
    fasta_file <- test_create_file("test.fasta", c(">A", "acg", ">B", "tgc"))
    test_cases <- list(
        "non-integer position" = list(loci = c("0", "1.5", "2"), expected_error = test_loci_read_failure_error),
        "multiple positions per line" = list(loci = c("0", "1 2", "3"), expected_error = test_loci_read_failure_error),
        "negative position" = list(loci = c("-1", "1", "2"), expected_error = test_loci_invalid_position_error),
        "missing position" = list(loci = c("0", "NA", "2"), expected_error = test_loci_invalid_position_error),
        "blank line" = list(loci = c("0", "", "2"), expected_error = test_loci_invalid_position_error),
        "duplicate position" = list(loci = c("0", "1", "1"), expected_error = test_loci_position_order_error),
        "unsorted positions" = list(loci = c("0", "2", "1"), expected_error = test_loci_position_order_error)
    )

    for (test_case in names(test_cases)) {
        data <- new.env(parent = emptyenv())
        loci_file <- test_create_file("test.loci", test_cases[[test_case]]$loci)
        result <- suppressWarnings(.read_msa(data, fasta_file, loci_file))

        expect_identical(result$status, .STATUS_FAILURE, info = test_case)
        expect_match(as.character(result$status_msg), test_cases[[test_case]]$expected_error,
                     fixed = TRUE, info = test_case)
        expect_null(data$msa, info = test_case)
    }
})

test_that(".read_msa fails with invalid loci count", {
    data <- new.env(parent = emptyenv())
    fasta_file <- test_create_file("test.fasta", c(">A", "acg", ">B", "tgc"))
    loci_file <- test_create_file("test.loci", c("1", "2"))

    result <- .read_msa(data, fasta_file, loci_file)

    expect_identical(result$status, .STATUS_FAILURE)
    expect_identical(as.character(result$status_msg), test_loci_invalid_loci_count_error)
    expect_null(data$msa)
})

test_that(".read_phenotype reads typical data", {
    data <- new.env(parent = emptyenv())
    file <- test_create_file("test.csv", c(
        "Isolate,Encapsulation,Resistance",
        "A,Encapsulated,Susceptible",
        "B,Non-encapsulated,Non-susceptible"
    ))

    result <- .read_phenotype(data, file)

    expect_identical(result$status, .STATUS_SUCCESS)
    expect_identical(data$phenotype, data.frame(
        Encapsulation = c("Encapsulated", "Non-encapsulated"),
        Resistance = c("Susceptible", "Non-susceptible"),
        row.names = c("A", "B"),
        stringsAsFactors = FALSE
    ))
})

test_that(".read_phenotype fails with no phenotype rows or columns", {
    test_cases <- list(
        "empty file" = list(lines = character(), message = test_phenotype_read_failure_error),
        "header only" = list(lines = "Isolate,Resistance", message = test_phenotype_no_data_error),
        "sample names only" = list(lines = c("Isolate", "A", "B"), message = test_phenotype_no_data_error)
    )

    for (test_case in names(test_cases)) {
        data <- new.env(parent = emptyenv())
        testfile <- test_create_file("test.csv", test_cases[[test_case]]$lines)

        result <- suppressWarnings(.read_phenotype(data, testfile))

        expect_identical(result$status, .STATUS_FAILURE, info = test_case)
        expect_match(as.character(result$status_msg), test_cases[[test_case]]$message, fixed = TRUE, info = test_case)
        expect_null(data$phenotype, info = test_case)
    }
})

test_that(".read_phenotype fails with invalid data", {
    data <- new.env(parent = emptyenv())
    # .read_phenotype() uses the first field as the row name (row.names = 1), so they must be unique.
    file <- test_create_file("test.csv", c("Isolate,Resistance", "A,Susceptible", "A,Non-susceptible"))

    result <- suppressWarnings(.read_phenotype(data, file))

    expect_identical(result$status, .STATUS_FAILURE)
    expect_match(as.character(result$status_msg), test_phenotype_read_failure_error, fixed = TRUE)
    expect_null(data$phenotype)
})

test_that(".determine_ranges reads range from sequence-region pragma", {
    data <- new.env(parent = emptyenv())
    # Set genes to end before the chromosome end.
    data$gff <- data.frame(type = "gene", start = c(200, 10), end = c(200000, 100))
    testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "##sequence-region chromosome 1 300000"
    ))

    expect_equal(.determine_ranges(data, testfile$datapath, test_region_count), c(1, 300000))
})

test_that(".determine_ranges reads range from region row", {
    data <- new.env(parent = emptyenv())
    region <- data.frame(type = "region", start = 1, end = 300000)
    genes <- data.frame(type = "gene", start = c(200, 10), end = c(200000, 100))
    data$gff <- rbind(region, genes)
    testfile <- test_create_file("test.gff3", "##gff-version 3")

    expect_equal(.determine_ranges(data, testfile$datapath, test_region_count), c(1, 300000))

    # If a matching sequence-region pragma is also present, the range must match.
    testfile_with_sequence_region <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "##sequence-region chromosome 1 300000"
    ))
    expect_equal(.determine_ranges(data, testfile_with_sequence_region$datapath, test_region_count), c(1, 300000))
})

test_that(".determine_ranges reads range from maximum feature end position", {
    data <- new.env(parent = emptyenv())
    data$gff <- data.frame(type = "gene", start = c(200, 10), end = c(200000, 100))
    testfile <- test_create_file("test.gff3", "##gff-version 3")

    expect_equal(.determine_ranges(data, testfile$datapath, test_region_count), c(1, 200000))
})

test_that(".determine_ranges fails with invalid ranges", {
    test_cases <- list(
        "conflicting ranges" = list(
            gff = data.frame(type = "region", start = 1, end = 300000),
            lines = "##sequence-region chromosome 1 200000",
            message = test_gff_conflicting_ranges_error
        ),
        "invalid region row start position" = list(
            gff = data.frame(type = "region", start = 2, end = 300000),
            lines = character(),
            message = test_gff_invalid_start_position_error
        ),
        "invalid sequence-region pragma start position" = list(
            gff = data.frame(type = character(), start = numeric(), end = numeric()),
            lines = "##sequence-region chromosome 2 300000",
            message = test_gff_invalid_start_position_error
        ),
        "short region row range" = list(
            gff = data.frame(type = "region", start = 1, end = 119999),
            lines = character(),
            message = test_gff_invalid_region_span_error
        ),
        "short sequence-region pragma range" = list(
            gff = data.frame(type = character(), start = numeric(), end = numeric()),
            lines = "##sequence-region chromosome 1 119999",
            message = test_gff_invalid_region_span_error
        ),
        "short range from feature end position" = list(
            gff = data.frame(type = "gene", start = 10, end = 119999),
            lines = character(),
            message = test_gff_invalid_region_span_error
        ),
        "multiple region rows" = list(
            gff = data.frame(type = c("region", "region"), start = c(1, 1), end = c(200000, 300000)),
            lines = character(),
            message = test_gff_multiple_regions_error
        ),
        "multiple sequence-region pragmas" = list(
            gff = data.frame(type = character(), start = numeric(), end = numeric()),
            lines = c("##sequence-region chromosome 1 200000", "##sequence-region chromosome 1 300000"),
            message = test_gff_multiple_regions_error
        )
    )

    for (test_case in names(test_cases)) {
        data <- new.env(parent = emptyenv())
        data$gff <- test_cases[[test_case]]$gff
        testfile <- test_create_file("test.gff3", c("##gff-version 3", test_cases[[test_case]]$lines))

        message <- tryCatch(.determine_ranges(data, testfile$datapath, test_region_count), error = conditionMessage)
        expect_match(message, test_cases[[test_case]]$message, fixed = TRUE, info = test_case)
    }
})

test_that(".determine_ranges fails with ranges less than 1 kilobase per region", {
    data <- new.env(parent = emptyenv())
    data$gff <- data.frame(type = character(), start = numeric(), end = numeric())
    testfile <- test_create_file("test.gff3", c("##gff-version 3", "##sequence-region chromosome 1 6000"))

    expect_equal(.determine_ranges(data, testfile$datapath, region_count = 6), c(1, 6000))

    message <- tryCatch(.determine_ranges(data, testfile$datapath, region_count = 12), error = conditionMessage)
    expect_match(message, test_gff_invalid_region_span_error, fixed = TRUE)
})

test_that(".read_gff inserts calculated IGRs and sorts the output", {
    data <- new.env(parent = emptyenv())
    # Both positions are within IGRs.
    data$outliers_direct <- data.frame(Pos_1 = 1500, Pos_2 = 3500)
    testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "##sequence-region chromosome 1 300000",
        "chromosome\t.\tgene\t2000\t3000\t.\t+\t.\tID=gene2;Name=test2",
        "chromosome\t.\tgene\t1\t1000\t.\t+\t.\tID=gene1;Name=test1"
    ))

    result <- .read_gff(data, testfile, test_region_count)

    expect_identical(result$status, .STATUS_SUCCESS)
    test_verify_gff_data(data,
                         c(1, 1001, 2000, 3001),
                         c(1000, 1999, 3000, 300000),
                         c("test1", "IGR_1k", "test2", "IGR_origin"))
})

test_that(".read_gff prefers gene features when available", {
    data <- new.env(parent = emptyenv())
    data$outliers_direct <- data.frame(Pos_1 = numeric(), Pos_2 = numeric())
    testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "##sequence-region chromosome 1 300000",
        "chromosome\t.\tgene\t1\t100\t.\t+\t.\tID=gene1;Name=gene1",
        "chromosome\t.\tCDS\t1\t100\t.\t+\t0\tID=cds1;Parent=gene1;Name=cds1",
        "chromosome\t.\tgene\t200\t300\t.\t+\t.\tID=gene2;Name=gene2",
        "chromosome\t.\tCDS\t200\t300\t.\t+\t0\tID=cds2;Parent=gene2;Name=cds2"
    ))

    result <- .read_gff(data, testfile, test_region_count)

    expect_identical(result$status, .STATUS_SUCCESS)
    test_verify_gff_data(data, c(1, 200), c(100, 300), c("gene1", "gene2"))
})

test_that(".read_gff uses CDS features when gene features are absent", {
    data <- new.env(parent = emptyenv())
    data$outliers_direct <- data.frame(Pos_1 = numeric(), Pos_2 = numeric())
    testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "##sequence-region chromosome 1 300000",
        "chromosome\t.\tCDS\t201\t300\t.\t+\t.\tID=cds2;Name=cds2",
        "chromosome\t.\tCDS\t1\t100\t.\t+\t.\tID=cds1;Name=cds1"
    ))

    result <- .read_gff(data, testfile, test_region_count)

    expect_identical(result$status, .STATUS_SUCCESS)
    test_verify_gff_data(data, c(1, 201), c(100, 300), c("cds1", "cds2"))
})

test_that(".read_gff fails without data", {
    data <- new.env(parent = emptyenv())
    testfile <- test_create_file("test.gff3", character())

    result <- suppressWarnings(.read_gff(data, testfile, test_region_count))

    expect_identical(result$status, .STATUS_FAILURE)
    expect_identical(as.character(result$status_msg), test_gff_no_data_error)
    expect_null(data$gff)
})

test_that(".read_gff fails with invalid data", {
    data <- new.env(parent = emptyenv())
    testfile <- test_create_file("test.gff3", c("##gff-version 3", "asd"))

    result <- suppressWarnings(.read_gff(data, testfile, test_region_count))

    expect_identical(result$status, .STATUS_FAILURE)
    expect_match(as.character(result$status_msg), test_gff_invalid_regions_error, fixed = TRUE)
    expect_null(data$gff)
})

test_that(".read_gff fails without features", {
    data <- new.env(parent = emptyenv())
    testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "chromosome\t.\tregion\t1\t300000\t.\t+\t.\tID=chromosome;Name=chromosome"
    ))

    result <- .read_gff(data, testfile, test_region_count)

    expect_identical(result$status, .STATUS_FAILURE)
    expect_identical(as.character(result$status_msg), test_gff_no_features_error)
    expect_null(data$gff)
})

test_that(".read_gff fails when range determination fails", {
    data <- new.env(parent = emptyenv())
    # Use multiple sequence-region pragmas to trigger the error.
    testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "##sequence-region chromosome 1 300000",
        "##sequence-region chromosome 1 200000",
        "chromosome\t.\tgene\t1\t6000\t.\t+\t.\tID=gene1;Name=gene1"
    ))

    result <- .read_gff(data, testfile, test_region_count)

    expect_identical(result$status, .STATUS_FAILURE)
    expect_null(data$gff)
    expect_match(as.character(result$status_msg), test_gff_invalid_regions_error, fixed = TRUE)
})

test_that(".read_gff fails when feature preparation fails", {
    data <- new.env(parent = emptyenv())
    # Use invalid positions to trigger the error.
    data$outliers_direct <- data.frame(Pos_1 = "a", Pos_2 = "b")
    testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        "##sequence-region chromosome 1 300000",
        "chromosome\t.\tgene\t1\t1000\t.\t+\t.\tID=gene1;Name=gene1"
    ))

    result <- .read_gff(data, testfile, test_region_count)

    expect_identical(result$status, .STATUS_FAILURE)
    expect_null(data$gff)
    expect_match(as.character(result$status_msg), test_gff_feature_preparation_error, fixed = TRUE)
})

test_that(".read_data fails without an outliers file", {
    data <- list2env(test_mock_data, parent = emptyenv())

    result <- .read_data(
        data = data,
        outliers_file = NULL,
        tree_file = NULL,
        fasta_file = NULL,
        loci_file = NULL,
        phenotype_file = NULL,
        gff_file = NULL,
        region_group_count = test_region_group_count,
        regions_per_group_count = test_regions_per_group_count
    )

    expect_identical(result$status, .STATUS_FAILURE)
    expect_identical(as.character(result$status_msg), test_outliers_missing_file_error)
    expect_identical(as.list(data)[names(test_mock_data)], test_mock_data)
})

test_that(".read_data fails without all tree files", {
    testfile <- test_create_file("test.outliers", c("1 2 3 1 1.0", "4 5 6 1 1.0"))
    test_cases <- list(
        "tree_file", "fasta_file", "loci_file",
        c("tree_file", "fasta_file"), c("tree_file", "loci_file"), c("fasta_file", "loci_file")
    )

    for (test_case in test_cases) {
        data <- list2env(test_mock_data, parent = emptyenv())

        result <- .read_data(
            data = data,
            outliers_file = testfile,
            # Use the same testfile for tree data, since its contents will not be checked.
            tree_file = if ("tree_file" %in% test_case) testfile,
            fasta_file = if ("fasta_file" %in% test_case) testfile,
            loci_file = if ("loci_file" %in% test_case) testfile,
            phenotype_file = NULL,
            gff_file = NULL,
            region_group_count = test_region_group_count,
            regions_per_group_count = test_regions_per_group_count
        )

        test_case_error <- paste(test_case, collapse = " and ")
        expect_identical(result$status, .STATUS_FAILURE, info = test_case_error)
        expect_identical(as.character(result$status_msg), test_tree_missing_files_error, info = test_case_error)
        expect_identical(as.list(data)[names(test_mock_data)], test_mock_data, info = test_case_error)
    }
})

test_that(".read_data clears not-loaded data on success", {
    data <- list2env(test_mock_data, parent = emptyenv())
    testfile <- test_create_file("test.outliers", c("1 2 3 1 1.0", "4 5 6 1 1.0"))

    result <- .read_data(
        data = data,
        outliers_file = testfile,
        tree_file = NULL,
        fasta_file = NULL,
        loci_file = NULL,
        phenotype_file = NULL,
        gff_file = NULL,
        region_group_count = test_region_group_count,
        regions_per_group_count = test_regions_per_group_count
    )

    expect_identical(result$status, .STATUS_SUCCESS)
    expect_setequal(names(data), test_data_fields)
    test_verify_outliers_data(data, c(1L, 4L), c(2L, 5L), c(3L, 6L), c(TRUE, TRUE), c(1.0, 1.0))
    for (field in setdiff(test_data_fields, c("outliers", "outliers_direct"))) {
        expect_null(data[[field]], info = field)
    }
    expect_identical(as.character(result$status_msg), "Files read:<br>- test.outliers")
})

test_that(".read_data fails when any file reader fails", {
    valid_testfiles <- list(
        outliers_file = test_create_file("test.outliers", c("1 2 3 1 1.0", "4 5 6 1 1.0")),
        tree_file = test_create_file("tree.nwk", "(A:1,B:2);"),
        fasta_file = test_create_file("test.fasta", c(">A", "acg", ">B", "tgc")),
        loci_file = test_create_file("test.loci", c("1", "2", "3")),
        phenotype_file = test_create_file("test.csv", c("Isolate,Resistance", "A,Susceptible", "B,Non-susceptible")),
        gff_file = NULL
    )
    invalid_testfiles <- list(
        outliers_file = test_create_file("test.outliers", "1 2 3"),
        tree_file = test_create_file("tree.nwk", c("(A:1,B:2);", "(A:2,B:3);")),
        fasta_file = test_create_file("test.fasta", c(">A", "acg", ">B", "tg")),
        loci_file = test_create_file("test.loci", c("1", "2")),
        phenotype_file = test_create_file("test.csv", character()),
        gff_file = test_create_file("test.gff3", c(
            "##gff-version 3",
            "chromosome\t.\tregion\t1\t300000\t.\t+\t.\tID=chromosome;Name=chromosome"
        ))
    )
    expected_messages <- c(
        outliers_file = test_outliers_read_failure_error,
        tree_file = test_tree_multiple_trees_error,
        fasta_file = test_fasta_invalid_sequence_lengths_error,
        loci_file = test_loci_invalid_loci_count_error,
        phenotype_file = test_phenotype_read_failure_error,
        gff_file = test_gff_no_features_error
    )

    for (test_case in names(invalid_testfiles)) {
        data <- list2env(test_mock_data, parent = emptyenv())
        testfiles <- valid_testfiles
        testfiles[[test_case]] <- invalid_testfiles[[test_case]]

        result <- suppressWarnings(.read_data(
            data = data,
            outliers_file = testfiles$outliers_file,
            tree_file = testfiles$tree_file,
            fasta_file = testfiles$fasta_file,
            loci_file = testfiles$loci_file,
            phenotype_file = testfiles$phenotype_file,
            gff_file = testfiles$gff_file,
            region_group_count = test_region_group_count,
            regions_per_group_count = test_regions_per_group_count
        ))

        expect_identical(result$status, .STATUS_FAILURE, info = test_case)
        expect_match(as.character(result$status_msg), expected_messages[[test_case]], fixed = TRUE, info = test_case)
        expect_identical(as.list(data)[names(test_mock_data)], test_mock_data, info = test_case)
    }
})

test_that(".read_data fails when circular plot preparation fails", {
    data <- list2env(test_mock_data, parent = emptyenv())
    # Use an outliers file with all MIs equal to trigger the error.
    outliers_testfile <- test_create_file("test.outliers", c("1 2 3 1 1.0", "4 5 6 1 1.0"))
    gene_ends <- seq_len(4) * 1000
    gff_testfile <- test_create_file("test.gff3", c(
        "##gff-version 3",
        sprintf("chromosome\t.\tgene\t%d\t%d\t.\t+\t.\tName=gene%d",
                gene_ends - 999, gene_ends, seq_along(gene_ends))
    ))

    result <- .read_data(
        data = data,
        outliers_file = outliers_testfile,
        tree_file = NULL,
        fasta_file = NULL,
        loci_file = NULL,
        phenotype_file = NULL,
        gff_file = gff_testfile,
        region_group_count = 2,
        regions_per_group_count = 2
    )

    expect_identical(result$status, .STATUS_FAILURE)
    expect_match(as.character(result$status_msg), test_circular_plot_preparation_error, fixed = TRUE)
    expect_match(as.character(result$status_msg), test_circular_plot_invalid_mi_range_error, fixed = TRUE)
    expect_identical(as.list(data)[names(test_mock_data)], test_mock_data)
})

test_that(".clear_data clears data", {
    data <- new.env(parent = emptyenv())
    for (field in test_data_fields) {
        data[[field]] <- TRUE
    }

    result <- .clear_data(data)

    expect_identical(result$status, .STATUS_SUCCESS)
    for (field in test_data_fields) {
        testthat::expect_null(data[[field]], info = field)
    }

    expected_status_msg <- paste0("Cleared the following data:<br><br>- ", paste(test_data_labels, collapse = "<br>- "))
    expect_identical(as.character(result$status_msg), expected_status_msg)
})

test_that(".clear_data without data to clear", {
    data <- new.env(parent = emptyenv())

    result <- .clear_data(data)

    expect_identical(result$status, .STATUS_SUCCESS)
    expect_identical(as.character(result$status_msg), "There was no data to clear.")
    for (field in test_data_fields) {
        testthat::expect_null(data[[field]], info = field)
    }
})
