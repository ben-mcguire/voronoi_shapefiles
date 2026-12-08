results <- lapply(fips_list, function(fips) {
  county_subset <- raw_data %>% filter(county_fips == fips)
  
  tryCatch(
    run_precinct_pipeline_for_county(fips, county_subset, my_counties),
    error = function(e) {
      message("Failed to process FIPS ", fips, ":")
      message(conditionMessage(e))
      NULL
    }
  )
})

# Filter successful results
results <- Filter(Negate(is.null), results)

# Combine outputs
all_precincts <- do.call(rbind, lapply(results, `[[`, "precincts"))
all_qc <- do.call(rbind, lapply(results, `[[`, "qc"))
all_points_with_match <- do.call(rbind, lapply(results, `[[`, "misclassified_points"))
all_summaries <- do.call(rbind, lapply(results, `[[`, "summary_row"))
all_voronoi_clipped <- do.call(rbind, lapply(results, `[[`, "vor_clipped"))
all_clustered_voronoi <- do.call(rbind, lapply(results, `[[`, "clustered_voronoi"))
all_primary_clusters <- do.call(rbind, lapply(results, `[[`, "primary_cluster_shapes"))
all_secondary_clusters <- do.call(rbind, lapply(results, `[[`, "secondary_cluster_shapes"))
