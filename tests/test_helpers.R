# Creates file information for an example data file.
test_example_file <- function(name) {
    data.frame(
        datapath = system.file("extdata", name, package = "GWESExplorer", mustWork = TRUE),
        name = name
    )
}

# Finds a Vega data set by name.
test_get_vega_dataset <- function(spec, dataset_name) {
    matching_dataset_indices <- which(vapply(spec$data,
                                             function(dataset) identical(dataset$name, dataset_name),
                                             TRUE))
    testthat::expect_length(matching_dataset_indices, 1)
    return(spec$data[[matching_dataset_indices]])
}
