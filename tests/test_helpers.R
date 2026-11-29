# Creates file information for an example data file.
test_example_file <- function(name) {
    data.frame(
        datapath = system.file("extdata", name, package = "GWESExplorer", mustWork = TRUE),
        name = name
    )
}

# Temporarily sets region count settings until the caller's scope exits.
test_set_region_counts <- function(groups, regions_per_group) {
    region_count_settings <- list(
        circular_plot_region_group_count = groups,
        circular_plot_regions_per_group_count = regions_per_group,
        circular_plot_region_count = groups * regions_per_group
    )
    previous_region_count_settings <- mget(names(region_count_settings), .settings)
    withr::defer(list2env(previous_region_count_settings, .settings), envir = parent.frame())
    list2env(region_count_settings, .settings)
}

# Finds a Vega data set by name.
test_get_vega_dataset <- function(spec, dataset_name) {
    matching_dataset_indices <- which(vapply(spec$data,
                                             function(dataset) identical(dataset$name, dataset_name),
                                             TRUE))
    testthat::expect_length(matching_dataset_indices, 1)
    return(spec$data[[matching_dataset_indices]])
}
