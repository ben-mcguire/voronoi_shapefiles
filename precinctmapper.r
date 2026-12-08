run_precinct_pipeline_for_county <- function(county_fips,
                                             raw_data,
                                             my_counties,
                                             statefp = '00', -- UPDATE STATE FIPS
                                             secondary_area_threshold = .5) {
  message("Processing county FIPS: ", county_fips)
  # Step 1: Filter data
  start_time <- Sys.time()
  message("Step 1: Filter")
  county_data <- raw_data %>% filter(county_fips == county_fips)
  if (nrow(county_data) == 0) stop("No geocoded data in county.")
  message("Finished Step 1 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 2: County boundary
  start_time <- Sys.time()
  message("Step 2: County Boundary")
  county_shape <- my_counties %>% filter(COUNTYFP == county_fips)
  if (nrow(county_shape) == 0) stop("No county geometry found.")
  message("Finished Step 2 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 3: Convert to sf and join to boundary
  start_time <- Sys.time()
  message("Step 3: Boundary Join")
  points_sf <- county_data %>%
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>%
    st_transform(3857)
  points_sf <- st_join(points_sf, county_shape %>% select(COUNTYFP), join = st_within, left = FALSE)
  message("Finished Step 3 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 4: Deduplicate to unique lat/lon
  start_time <- Sys.time()
  message("Step 4: Dedupe")
  points_unique <- points_sf %>%
    distinct(geometry, .keep_all = TRUE) %>%
    mutate(HOUSEHOLD_ID = row_number())
  points_sf <- st_join(points_sf, points_unique %>% select(HOUSEHOLD_ID), join = st_equals)
  message("Finished Step 4 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 5: Voronoi tessellation
  start_time <- Sys.time()
  message("Step 5: Voronoi Tessellation")
  coords <- st_coordinates(points_unique)
  vor_raw <- deldir(coords[, 1], coords[, 2], rw = as.numeric(st_bbox(county_shape)))
  tiles <- tile.list(vor_raw)
  vor_polys <- lapply(tiles, function(tile) {
    ring <- cbind(tile$x, tile$y)
    if (!all(ring[1, ] == ring[nrow(ring), ])) ring <- rbind(ring, ring[1, ])
    st_polygon(list(ring))
  })
  vor_sf <- st_sf(HOUSEHOLD_ID = points_unique$HOUSEHOLD_ID,
                  geometry = st_sfc(vor_polys, crs = st_crs(points_unique)))
  message("Finished Step 5 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 6: Join precincts and clip to the county border
  start_time <- Sys.time()
  message("Step 6: Clipping")
  household_lookup <- points_sf %>%
    st_drop_geometry() %>%
    distinct(HOUSEHOLD_ID, precinct_cd)
  vor_with_data <- vor_sf %>%
    left_join(household_lookup, by = "HOUSEHOLD_ID") %>%
    st_intersection(county_shape)
  message("Finished Step 6 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 7: Contiguity Grouping
  start_time <- Sys.time()
  message("Step 7: Contiguity Grouping")
  
  # Explode to polygon level
  exploded <- vor_with_data %>%
    sf::st_collection_extract("POLYGON") %>%
    dplyr::filter(!sf::st_is_empty(geometry)) %>%
    sf::st_cast("POLYGON", warn = FALSE) %>%
    dplyr::mutate(piece_id = dplyr::row_number())
  
  # Group by precinct and assign spatially connected clusters
  component_groups <- exploded %>%
    group_by(precinct_cd) %>%
    group_split() %>%
    map_dfr(function(group) {
      group <- group %>% mutate(group_id = NA_integer_)
      if (nrow(group) == 1) {
        group$group_id <- 1L
        return(group)
      }
      
      adj <- st_relate(group, pattern = "F***1****")
      adj_mat <- as.matrix(adj)
      g <- igraph::graph_from_adjacency_matrix(adj_mat, mode = "undirected")
      group$group_id <- igraph::components(g)$membership
      return(group)
    })
  
  # Convert back to multipolygon
  component_groups <- component_groups %>%
    filter(!st_is_empty(geometry)) %>%
    st_make_valid()
  
  clustered_voronoi <- component_groups %>%
    mutate(group_id = as.integer(group_id)) %>%
    st_cast("MULTIPOLYGON", warn = FALSE)
  
  # Step 7 diagnostics
  message("Step 7 diagnostic:")
  message("Distinct precincts: ", clustered_voronoi %>% st_drop_geometry() %>% pull(precinct_cd) %>% n_distinct())
  message("Total rows in clustered_voronoi: ", nrow(clustered_voronoi))
  group_count <- clustered_voronoi %>%
    st_drop_geometry() %>%
    count(precinct_cd, group_id)
  message("Precincts with >1 cluster: ", sum(group_count %>% count(precinct_cd) %>% pull(n) > 1))
  
  message("Finished Step 7 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 8: Thresholding and tagging
  start_time <- Sys.time()
  message("Step 8: Thresholding and tagging")
  
  # Diagnostic: Ensure group_id is not being lost
  message("Step 8 diagnostics:")
  message("Rows in clustered_voronoi: ", nrow(clustered_voronoi))
  
  group_id_counts <- clustered_voronoi %>%
    st_drop_geometry() %>%
    count(precinct_cd, group_id)
  
  message("Total clusters: ", nrow(group_id_counts))
  message("Precincts with >1 cluster: ", sum(group_id_counts %>% count(precinct_cd) %>% pull(n) > 1))
  message("Sample group_id values: ", paste(unique(head(clustered_voronoi$group_id, 20)), collapse = ", "))
  
  # Calculate area per (precinct_cd, group_id) without collapsing geometry
  cluster_areas <- clustered_voronoi %>%
    mutate(area = st_area(geometry)) %>%
    st_drop_geometry() %>%
    group_by(precinct_cd, group_id) %>%
    summarize(area = sum(area), .groups = "drop")
  
  # Compute max area per precinct
  max_area_lookup <- cluster_areas %>%
    group_by(precinct_cd) %>%
    summarize(max_area = max(area), .groups = "drop")
  
  # Join max area and tag clusters
  cluster_areas_tagged <- cluster_areas %>%
    left_join(max_area_lookup, by = "precinct_cd") %>%
    mutate(
      is_primary = area == max_area,
      keep_as_is = area >= secondary_area_threshold * max_area
    ) %>%
    group_by(precinct_cd) %>%
    arrange(desc(area)) %>%
    mutate(tagged_code = ifelse(is_primary, precinct_cd, paste0(precinct_cd, "$", row_number()))) %>%
    ungroup()
  
  # Join tagging info back to geometry
  clustered_voronoi <- clustered_voronoi %>%
    left_join(cluster_areas_tagged, by = c("precinct_cd", "group_id")) %>%
    mutate(
      NEW_PRECINCT = ifelse(keep_as_is, tagged_code, NA_character_),
      was_reassigned = is.na(NEW_PRECINCT)
    )
  
  # --- Step 15: Primary + Secondary Cluster Shapes ---
  primary_cluster_shapes <- clustered_voronoi %>%
    filter(keep_as_is | was_reassigned) %>%
    group_by(precinct_cd) %>%
    summarize(geometry = st_union(geometry), .groups = "drop") %>%
    mutate(CLUSTER_TYPE = "Primary", COUNTYFP = county_fips)
  
  secondary_cluster_shapes <- clustered_voronoi %>%
    filter(!is_primary) %>%
    group_by(precinct_cd, group_id) %>%
    summarize(geometry = st_union(geometry), .groups = "drop") %>%
    mutate(CLUSTER_TYPE = "Secondary", COUNTYFP = county_fips)
  
  # Diagnostic: count how many clusters are marked for reassignment
  message("Step 8: Clusters below threshold (will be reassigned): ", 
          sum(clustered_voronoi$was_reassigned, na.rm = TRUE))
  message("Finished Step 8 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 9: Reassignment
  start_time <- Sys.time()
  message("Step 9: Reassignment")
  
  # Reassign small fragments
  if (any(clustered_voronoi$was_reassigned, na.rm = TRUE)) {
    
    primary_centroids <- clustered_voronoi %>%
      filter(!is.na(NEW_PRECINCT)) %>%
      group_by(NEW_PRECINCT) %>%
      summarize(geometry = st_union(geometry), .groups = "drop") %>%
      mutate(centroid = st_centroid(geometry))
    
    reassigned <- clustered_voronoi %>%
      filter(was_reassigned & !st_is_empty(geometry) & !is.na(geometry))
    
    if (nrow(reassigned) > 0 && nrow(primary_centroids) > 0) {
      nearest_idx <- st_nearest_feature(reassigned, primary_centroids)
      
      reassigned <- reassigned %>%
        mutate(NEW_PRECINCT = primary_centroids$NEW_PRECINCT[nearest_idx])
      
      # Recombine
      clustered_voronoi <- clustered_voronoi %>%
        filter(!was_reassigned) %>%
        bind_rows(reassigned)
    }
  }
  
  message("Finished Step 9 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Pre-smoothing to Clean up Tha Noise
  clustered_voronoi <- clustered_voronoi %>%
    filter(!st_is_empty(geometry)) %>%
    st_make_valid() %>%
    ms_simplify(keep = 0.5, keep_shapes = TRUE) %>%
    st_make_valid()
  
  # Step 9b: Second-pass reassignment of disconnected fragments
  start_time <- Sys.time()
  message("Step 9b: Second-pass reassignment of disconnected fragments")
  
  # 1. Explode into single-part polygons and validate geometry
  clustered_voronoi_2 <- clustered_voronoi %>%
    filter(!is.na(NEW_PRECINCT)) %>%
    st_cast("POLYGON", warn = FALSE) %>%
    st_make_valid() %>%
    mutate(piece_id_2 = row_number())
  
  # 2. Group by NEW_PRECINCT and assign spatial clusters using strict logic
  reclustered <- clustered_voronoi_2 %>%
    group_by(NEW_PRECINCT) %>%
    group_split() %>%
    map_dfr(function(group) {
      group <- group %>% mutate(group_id_2 = NA_integer_)
      if (nrow(group) == 1) {
        group$group_id_2 <- 1L
        return(group)
      }
      
      disjoint_mat <- st_disjoint(group, sparse = FALSE)
      adj_mat <- !disjoint_mat
      diag(adj_mat) <- FALSE
      g <- igraph::graph_from_adjacency_matrix(adj_mat, mode = "undirected")
      group$group_id_2 <- igraph::components(g)$membership
      return(group)
    }) %>%
    mutate(group_id_2 = as.integer(group_id_2))
  # 3. Compute area per NEW_PRECINCT + group_id_2
  cluster_areas_2 <- reclustered %>%
    mutate(area = as.numeric(st_area(geometry))) %>%
    group_by(NEW_PRECINCT, group_id_2) %>%
    summarize(area = sum(area), .groups = "drop")
  # 4. Identify max area per NEW_PRECINCT
  max_area_lookup_2 <- cluster_areas_2 %>%
    group_by(NEW_PRECINCT) %>%
    summarize(max_area = max(area), .groups = "drop")
  # 5. Tag cluster status (primary, large enough to keep, or not)
  cluster_areas_tagged_2 <- cluster_areas_2 %>%
    left_join(st_drop_geometry(max_area_lookup_2), by = "NEW_PRECINCT") %>%
    mutate(
      is_primary_2 = area == max_area,
      keep_as_is_2 = area >= secondary_area_threshold * max_area
    )
  message("Step 9b diagnostic: NEW_PRECINCTs with >1 cluster: ",
          sum(cluster_areas_tagged_2 %>% count(NEW_PRECINCT) %>% pull(n) > 1))
  
  # 6. Join tagging info back to reclustered polygons
  #    Drop any conflicting columns first (area, max_area, etc.)
  reclustered <- reclustered %>%
    select(-any_of(c("area", "max_area", "is_primary_2", "keep_as_is_2", "needs_reassignment_2"))) %>%
    left_join(
      cluster_areas_tagged_2 %>% st_drop_geometry(),
      by = c("NEW_PRECINCT", "group_id_2")
    ) %>%
    mutate(needs_reassignment_2 = !keep_as_is_2)
  message("Step 9b diagnostic: clusters to reassign: ",
          sum(reclustered$needs_reassignment_2, na.rm = TRUE))
  
  # 7. Reassign only disconnected, small fragments
  if (any(reclustered$needs_reassignment_2, na.rm = TRUE)) {
    fragments <- reclustered %>%
      filter(needs_reassignment_2 & !st_is_empty(geometry) & !is.na(geometry))
    
    valid_targets <- reclustered %>%
      filter(!needs_reassignment_2) %>%
      group_by(NEW_PRECINCT) %>%
      summarize(geometry = st_union(geometry), .groups = "drop") %>%
      mutate(centroid = st_centroid(geometry))
    
    if (nrow(fragments) > 0 && nrow(valid_targets) > 0) {
      nearest_idx <- st_nearest_feature(fragments, valid_targets)
      
      reassigned <- fragments %>%
        mutate(reassigned_precinct = valid_targets$NEW_PRECINCT[nearest_idx]) %>%
        select(-NEW_PRECINCT) %>%
        rename(NEW_PRECINCT = reassigned_precinct)
      
      # Check how many reassigned fragments actually changed precinct
      reassignment_check <- fragments %>%
        st_drop_geometry() %>%
        select(piece_id_2, original_precinct = NEW_PRECINCT) %>%
        left_join(
          reassigned %>% st_drop_geometry() %>% select(piece_id_2, reassigned_precinct = NEW_PRECINCT),
          by = "piece_id_2"
        ) %>%
        mutate(precinct_changed = original_precinct != reassigned_precinct)
      
      n_reassigned_total <- nrow(reassignment_check)
      n_precinct_changed <- sum(reassignment_check$precinct_changed, na.rm = TRUE)
      message("Step 9b diagnostic: fragments reassigned: ", n_reassigned_total)
      message("Step 9b diagnostic: fragments reassigned to a different precinct: ", n_precinct_changed)
      
      reclustered <- reclustered %>%
        filter(!needs_reassignment_2) %>%
        bind_rows(reassigned)
    }
  }
  # 8. Finalize and clean up
  clustered_voronoi <- reclustered %>%
    st_cast("MULTIPOLYGON", warn = FALSE) %>%
    select(-group_id_2, -is_primary_2, -keep_as_is_2, -needs_reassignment_2)
  
  message("Finished Step 9b in ", round(Sys.time() - start_time, 2), " seconds.")
  
  # Step 10: Polygon union
  start_time <- Sys.time()
  message("Step 10: Polygon Union")
  
  final_voronoi <- clustered_voronoi %>%
    filter(!is.na(NEW_PRECINCT)) %>%
    mutate(precinct_cd = NEW_PRECINCT) %>%
    group_by(precinct_cd) %>%
    summarize(geometry = st_union(geometry), .groups = "drop")
  
  message("Finished Step 10 in ", round(Sys.time() - start_time, 2), " seconds.")
  
  start_time <- Sys.time()
  message("Step 11: Centroids")
  
  # Step 11: Centroid assignment
  precinct_centroids <- points_sf %>%
    group_by(precinct_cd) %>%
    summarize(geometry = st_centroid(st_union(geometry)), .groups = "drop") %>%
    st_transform(4326) %>%
    mutate(
      centroid_lat = st_coordinates(geometry)[, 2],
      centroid_lon = st_coordinates(geometry)[, 1]
    ) %>%
    select(precinct_cd, centroid_lat, centroid_lon)
  
  # Safe county centroid fallback
  empty_precincts <- final_voronoi %>%
    filter(!precinct_cd %in% precinct_centroids$precinct_cd) %>%
    st_centroid() %>%
    st_transform(4326) %>%
    mutate(
      centroid_lat = st_coordinates(geometry)[, 2],
      centroid_lon = st_coordinates(geometry)[, 1]
    ) %>%
    select(precinct_cd, centroid_lat, centroid_lon)
  
  centroid_table <- bind_rows(precinct_centroids, empty_precincts)
  
  clean_precincts <- final_voronoi %>%
    left_join(st_drop_geometry(centroid_table), by = "precinct_cd") %>%
    mutate(COUNTYFP = county_fips, STATEFP = statefp)
  
  message("Finished Step 11 in ", round(Sys.time() - start_time, 2), " seconds.")
  start_time <- Sys.time()
  message("Step 12: Smoothing")
  
  # Step 12: Smoothing and household count
  clean_precincts <- clean_precincts %>%
    filter(!st_is_empty(geometry)) %>%
    st_make_valid() %>%
    filter(st_geometry_type(geometry) %in% c("POLYGON", "MULTIPOLYGON"))
  
  clean_precincts_smoothed <- clean_precincts %>%
    ms_simplify(keep = 0.03, keep_shapes = TRUE) %>%
    st_make_valid() %>%
    st_buffer(0)
  
  household_counts <- points_sf %>%
    st_drop_geometry() %>%
    count(precinct_cd, name = "household_count")
  clean_precincts_smoothed <- clean_precincts_smoothed %>%
    left_join(household_counts, by = "precinct_cd")
  message("Finished Step 12 in ", round(Sys.time() - start_time, 2), " seconds.")
  start_time <- Sys.time()
  message("Step 13: Misclassification")
  
  # Step 13: Misclassification logic
  points_sf <- points_sf %>%
    mutate(base_precinct = gsub("\\$.*", "", precinct_cd))
  polygons_norm <- clean_precincts_smoothed %>%
    mutate(base_precinct = gsub("\\$.*", "", precinct_cd))
  point_matches <- st_within(points_sf, polygons_norm)
  matched <- sapply(point_matches, function(x) if (length(x) == 0) NA else polygons_norm$base_precinct[x[1]])
  points_sf$match_status <- points_sf$base_precinct == matched
  misclass_summary <- points_sf %>%
    st_drop_geometry() %>%
    group_by(base_precinct) %>%
    summarize(
      n_misclassified = sum(!match_status, na.rm = TRUE),
      pct_misclassified = n_misclassified / n()
    ) %>%
    rename(precinct_cd = base_precinct)
  message("Finished Step 13 in ", round(Sys.time() - start_time, 2), " seconds.")
  start_time <- Sys.time()
  message("Step 14: QC")
  
  # Step 14: QC summary table
  raw_summary <- raw_data %>%
    filter(county_fips == county_fips) %>%
    count(STATEFP = statefp, COUNTYFP = county_fips, precinct_cd, name = "total_rows_raw")
  final_summary <- points_sf %>%
    st_drop_geometry() %>%
    count(STATEFP = statefp, COUNTYFP = county_fips, precinct_cd, name = "final_addresses")
  fallback_precincts <- empty_precincts %>%
    st_drop_geometry() %>%
    select(precinct_cd) %>%
    mutate(used_county_centroid = TRUE)
  
  qc_table <- raw_summary %>%
    left_join(st_drop_geometry(final_summary), by = c("STATEFP", "COUNTYFP", "precinct_cd")) %>%
    mutate(
      final_addresses = replace_na(final_addresses, 0),
      addresses_removed = total_rows_raw - final_addresses
    ) %>%
    left_join(st_drop_geometry(fallback_precincts), by = "precinct_cd") %>%
    mutate(used_county_centroid = replace_na(used_county_centroid, FALSE)) %>%
    left_join(st_drop_geometry(misclass_summary), by = "precinct_cd") %>%
    mutate(
      n_misclassified = replace_na(n_misclassified, 0),
      pct_misclassified = replace_na(pct_misclassified, 0)
    )
  
  summary_row <- tibble(
    STATEFP = statefp,
    COUNTYFP = county_fips,
    total_raw_rows = nrow(county_data),
    unique_households = nrow(points_unique),
    n_precincts = length(unique(points_sf$precinct_cd)),
    pct_in_primary_clusters = round(sum(clustered_voronoi$is_primary, na.rm = TRUE) / nrow(clustered_voronoi), 3),
    n_precincts_gt_10pct_reassigned = sum(qc_table$pct_misclassified * 100 > 10),
    n_households_correct = sum(points_sf$match_status, na.rm = TRUE),
    pct_households_correct = round(mean(points_sf$match_status, na.rm = TRUE) * 100, 1)
  )
  
  # Normalize precinct codes to remove suffixes like $2
  clean_precincts_smoothed <- clean_precincts_smoothed %>%
    mutate(PRECINCT_CODE_BASE = gsub("\\$.*", "", precinct_cd)) %>%
    group_by(PRECINCT_CODE_BASE) %>%
    summarize(
      geometry = st_union(geometry),
      household_count = sum(household_count, na.rm = TRUE),
      centroid_lat = mean(centroid_lat, na.rm = TRUE),
      centroid_lon = mean(centroid_lon, na.rm = TRUE),
      STATEFP = first(STATEFP),
      COUNTYFP = first(COUNTYFP),
      .groups = "drop"
    ) %>%
    rename(precinct_cd = PRECINCT_CODE_BASE)
  
  final_voronoi <- final_voronoi %>%
    mutate(COUNTYFP = county_fips)
  
  # Make sure county_shape has COUNTYFP
  county_shape <- county_shape %>%
    mutate(COUNTYFP = county_fips)
  
  message("Returning results:")
  message("- precincts: ", nrow(clean_precincts_smoothed))
  message("- qc: ", nrow(qc_table))
  message("- summary_row: ", nrow(summary_row))
  
  return(list(
    precincts = clean_precincts_smoothed,
    qc = qc_table,
    summary_row = summary_row,
    misclassified_points = points_sf,
    vor_clipped = vor_with_data,
    clustered_voronoi = final_voronoi,
    primary_cluster_shapes = primary_cluster_shapes,
    secondary_cluster_shapes = secondary_cluster_shapes
  ))
}
