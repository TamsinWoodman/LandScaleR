#' Run allocation of land covers to the reference map
#'
#' This function will run the allocation of all land cover change (delta) values
#'   from a coarse-scale map to a fine-scale reference map.
#'
#' To explain how the land cover allocation method works, assume that cropland
#'   increases in a coarse-scale grid cell by 90 km^2 and pasture increases by
#'   10 km^2. In the same cell, primary vegetation decreases by 60 km^2 and
#'   secondary vegetation by 40 km^2. The algorithm will allocate land cover
#'   proportionally in order of largest to smallest, so 54 km^2 of primary
#'   vegetation will first be converted to cropland, then 36 km^2 of secondary
#'   vegetation will become cropland. The algorithm then moves to the pasture,
#'   and will convert 6 km^2 of primary vegetation into pasture followed by 4
#'   km^2 of secondary vegetation.
#'
#'   For the conversion of 60 km^2 primary vegetation to cropland, all
#'   fine-scale cells that contain primary vegetation and occur within the
#'   coarse-scale grid cell are selected. The kernel density for cropland is
#'   calculated for each of the selected cells. The algorithm works through the
#'   selected cells in order of highest to lowest kernel density, and converts
#'   all available primary vegetation to cropland until the 60 km^2 has all been
#'   allocated. If multiple selected cells have a kernel density value of zero,
#'   the algorithm randomly orders these cells for allocation.
#'
#' @param LC_allocation_params `LC_allocation_params` object containing all the
#'   parameters required to allocate land cover change to a reference map for a
#'   single timestep.
#'
#' @return New land cover data frame at the same resolution as the given
#'   reference map with the specified land cover change areas allocated.
runLCAllocation <- function(LC_allocation_params) {

  print(paste0("Starting land cover allocation..."))
  allocation_start_time <- Sys.time()

  # Extract variables from object
  LC_deltas <- slot(LC_allocation_params,
                    "LC_deltas")
  ref_map <- slot(LC_allocation_params,
                  "ref_map")
  kernel_radius <- slot(LC_allocation_params,
                        "kernel_radius")
  random_seed <- slot(LC_allocation_params,
                      "random_seed")
  stochasticity <- slot(LC_allocation_params,
                        "stochasticity")

  LC_deltas_df <- slot(LC_deltas,
                       "LC_map")
  ref_map_df <- slot(ref_map,
                     "LC_map")
  agg_ref_map_df <- slot(ref_map,
                         "agg_LC_map")
  LC_classes <- slot(ref_map,
                     "LC_classes")
  ref_map_cell_resolution <- slot(ref_map,
                                  "cell_resolution")

  kernel_xy_dist <- calculateXYKernelDistances(ref_map_cell_resolution = ref_map_cell_resolution,
                                               kernel_radius = kernel_radius)

  # Set up cluster for parallelisation
  number_cores <- parallel::detectCores() - 2
  print(paste0("Using ",
               number_cores,
               " threads for land cover allocation"))
  downscaling_cluster <- parallel::makeCluster(number_cores)

  ## Export functions needed for downscaling to each node
  parallel::clusterExport(cl = downscaling_cluster,
                          varlist = c("getLCTransitions",
                                      "allocateLCTransitions",
                                      "calculateLCDeltaProportion",
                                      "getCellsForAllocation",
                                      "calculateKernelDensitiesForOneCell",
                                      "findNeighbourCells",
                                      "kernelDensityFunction",
                                      "sortKernelDensities",
                                      "sortCellsForAllocation",
                                      "getCellsForAllocationKdNotZero",
                                      "getCellsForAllocationKdZero",
                                      "randomiseDataFrame",
                                      "getActualConversions",
                                      "updateRefMapWithLCConversions",
                                      "updateOneRefMapCellWithLCConversions",
                                      "updateOneAggRefMapCellWithLCConversions",
                                      "updateOneLCDeltasCellWithLCConversions",
                                      "updateLCToDelta",
                                      "updateLCFromDelta"))
  parallel::clusterEvalQ(cl = downscaling_cluster,
                         {library("raster")})

  # Loop through the rows in the updated_LC_deltas_df data frame
  updated_LC_maps_list <- parallel::parApply(cl = downscaling_cluster,
                                             LC_deltas_df,
                                             1,
                                             FUN = downscaleLCForOneCoarseCell,
                                             ref_map_df = ref_map_df,
                                             agg_ref_map_df = agg_ref_map_df,
                                             LC_classes = LC_classes,
                                             kernel_xy_dist = kernel_xy_dist,
                                             stochasticity = stochasticity,
                                             random_seed = random_seed)

  # Stop the cluster
  parallel::stopCluster(downscaling_cluster)

  # updated_LC_maps_list <- apply(LC_deltas_df,
  #                                            1,
  #                                            FUN = downscaleLCForOneCoarseCell,
  #                                            ref_map_df = ref_map_df,
  #                                            agg_ref_map_df = agg_ref_map_df,
  #                                            LC_classes = LC_classes,
  #                                            kernel_xy_dist = kernel_xy_dist,
  #                               stochasticity = stochasticity,
  #                                            random_seed = random_seed)

  # Combine the lists back into the three LC maps
  updated_ref_map_df <- do.call(rbind,
                                lapply(updated_LC_maps_list,
                                       `[[` ,
                                       1))
  updated_agg_ref_map_df <- do.call(rbind,
                                 lapply(updated_LC_maps_list,
                                        `[[`,
                                        2))
  updated_LC_deltas_df <- do.call(rbind,
                                  lapply(updated_LC_maps_list,
                                         `[[`,
                                         3))

  updated_ref_map <- ref_map
  slot(updated_ref_map,
       "LC_map") <- updated_ref_map_df
  slot(updated_ref_map,
       "agg_LC_map") <- updated_agg_ref_map_df

  updated_LC_deltas <- LC_deltas
  slot(updated_LC_deltas,
       "LC_map") <- updated_LC_deltas_df

  allocated_LCs <- new("LCAllocationParams",
                       ref_map = updated_ref_map,
                       LC_deltas = updated_LC_deltas,
                       kernel_radius = kernel_radius,
                       stochasticity = stochasticity,
                       random_seed = random_seed)

  # Time check
  allocation_end_time <- Sys.time()
  timeCheckMessage(allocation_start_time,
                   allocation_end_time,
                   "Completed land cover allocation in ")

  return(allocated_LCs)
}

downscaleLCForOneCoarseCell <- function(LC_deltas_cell,
                                        ref_map_df,
                                        agg_ref_map_df,
                                        LC_classes,
                                        kernel_xy_dist,
                                        stochasticity,
                                        random_seed) {

  # get cell ID and cell
  coarse_ID <- LC_deltas_cell["coarse_ID"]

  # Get reference map cells that are assigned to this coarse-scale cell
  assigned_ref_map_cells <- ref_map_df[ref_map_df$coarse_ID == coarse_ID, ]
  agg_ref_map_cell <- agg_ref_map_df[agg_ref_map_df$coarse_ID == coarse_ID, ]

  # Get transition matrix showing area of LU conversion between each LC class
  LC_transitions <- getLCTransitions(LC_deltas_cell = LC_deltas_cell,
                                     LC_classes = LC_classes)

  updated_LC_maps <- allocateLCTransitions(LC_transitions = LC_transitions,
                                           agg_ref_map_cell = agg_ref_map_cell,
                                           initial_ref_map_df = ref_map_df,
                                           assigned_ref_map_cells = assigned_ref_map_cells,
                                           coarse_ID = coarse_ID,
                                           kernel_xy_dist = kernel_xy_dist,
                                           stochasticity = stochasticity,
                                           random_seed = random_seed,
                                           LC_deltas_cell = LC_deltas_cell)

  return(updated_LC_maps)
}

#' Get the transition matrix for one cell
#'
#' The transition matrix determines the area of land cover change that is
#'   converted to each land cover class.
#'
#' @param LC_deltas_cell One row of a land cover deltas data frame, which
#'   corresponds to one coarse-scale grid cell.
#' @param LC_classes Vector of land cover classes in the coarse-scale grid cell.
#'
#' @return Data frame giving order and magniture of land cover transitions.
getLCTransitions <- function(LC_deltas_cell,
                             LC_classes) {

  # Get delta values only
  LC_deltas_vector <- unlist(LC_deltas_cell)
  LC_deltas_only <- LC_deltas_vector[LC_classes]

  # Get increasing and decreasing LC deltas
  inc_LC_deltas <- LC_deltas_only[LC_deltas_only > 0]
  dec_LC_deltas <- LC_deltas_only[LC_deltas_only < 0]

  # Can't allocated any land cover if the LC deltas are 0, so return NA
  if (length(inc_LC_deltas) == 0 | length(dec_LC_deltas) == 0) {
    return(NULL)
  }

  # Sort increasing and decreasing LC deltas
  inc_LC_deltas_sorted <- sort(inc_LC_deltas,
                               decreasing = TRUE)
  dec_LC_deltas_sorted <- sort(dec_LC_deltas)

  # Sum LC deltas
  total_cell_LC_deltas <- sum(inc_LC_deltas_sorted)

  LC_transitions <- data.frame(LC_to_name = rep(names(inc_LC_deltas_sorted),
                                                each = length(dec_LC_deltas_sorted)),
                               LC_from_name = rep(names(dec_LC_deltas_sorted),
                                                  times = length(inc_LC_deltas_sorted)))

  LC_transitions$LC_conversion <- apply(LC_transitions,
                                        1,
                                        calculateLCDeltaProportion,
                                        inc_LC_deltas = inc_LC_deltas_sorted,
                                        total_cell_LC_deltas = total_cell_LC_deltas,
                                        dec_LC_deltas = dec_LC_deltas_sorted)

  return(LC_transitions)
}

calculateLCDeltaProportion <- function(LC_transitions,
                                       inc_LC_deltas_sorted,
                                       total_cell_LC_deltas,
                                       dec_LC_deltas_sorted) {

  inc_LC_name <- LC_transitions["LC_to_name"]
  inc_LC_delta <- inc_LC_deltas_sorted[inc_LC_name]
  inc_LC_delta_proportion <- inc_LC_delta / total_cell_LC_deltas

  dec_LC_name <- LC_transitions["LC_from_name"]
  dec_LC_delta <- dec_LC_deltas_sorted[dec_LC_name]
  dec_LC_delta_area <- dec_LC_delta * inc_LC_delta_proportion

  return(dec_LC_delta_area)
}

allocateLCTransitions <- function(LC_transitions,
                                  agg_ref_map_cell,
                                  initial_ref_map_df,
                                  assigned_ref_map_cells,
                                  coarse_ID,
                                  kernel_xy_dist,
                                  stochasticity,
                                  random_seed,
                                  LC_deltas_cell) {

  updated_assigned_ref_map_cells <- assigned_ref_map_cells
  updated_agg_ref_map_cell <- agg_ref_map_cell
  updated_LC_deltas_cell <- LC_deltas_cell

  if (!is.null(LC_transitions)) {

    for (i in 1:nrow(LC_transitions)) {

      LC_to_name <- LC_transitions[i , "LC_to_name"]
      LC_from_name <- LC_transitions[i , "LC_from_name"]
      LC_conversion_area <- abs(LC_transitions[i , "LC_conversion"])

      # Check if aggregated reference map cell contains the land cover class to be converted
      if (updated_agg_ref_map_cell[ , LC_from_name] > 0) {

        # Get cells for land cover allocation
        cells_for_allocation <- getCellsForAllocation(ref_map_df = updated_assigned_ref_map_cells,
                                                      LC_from_name = LC_from_name,
                                                      coarse_ID = coarse_ID)

        if (nrow(cells_for_allocation) >= 1) {

          # Calculate kernel densities
          cells_for_allocation[ , "kernel_density"] <- apply(cells_for_allocation,
                                                             1,
                                                             calculateKernelDensitiesForOneCell,
                                                             ref_map_df = initial_ref_map_df,
                                                             LC_class = LC_to_name,
                                                             kernel_xy_dist = kernel_xy_dist)

          # Sort for cells for allocation depending on whether kernel density > 0 or kernel density == 0
          cells_for_allocation_sorted <- sortCellsForAllocation(cells_for_allocation = cells_for_allocation,
                                                                random_seed = random_seed)

          # Allocate land cover change
          cells_with_allocation <- getActualConversions(cells_for_allocation = cells_for_allocation_sorted,
                                                        LC_from_name = LC_from_name,
                                                        LC_conversion_area = LC_conversion_area,
                                                        stochasticity = stochasticity,
                                                        random_seed = random_seed)

          # Update the coarse-scale cell and all corresponding fine-scale cells
          # Update the reference map with new land cover areas
          updated_assigned_ref_map_cells <- updateRefMapWithLCConversions(ref_map_df = updated_assigned_ref_map_cells,
                                                                          LC_conversion_df = cells_with_allocation,
                                                                          LC_from_name = LC_from_name,
                                                                          LC_to_name = LC_to_name)

          # Calculate total conversion value
          total_conversion <- sum(cells_with_allocation$actual_conversion)

          # Update aggregated reference map
          updated_agg_ref_map_cell <- updateOneAggRefMapCellWithLCConversions(agg_ref_map_cell = updated_agg_ref_map_cell,
                                                                              total_conversion = total_conversion,
                                                                              LC_from_name = LC_from_name,
                                                                              LC_to_name = LC_to_name)

          # Update LC deltas
          updated_LC_deltas_cell <- updateOneLCDeltasCellWithLCConversions(LC_deltas_cell = updated_LC_deltas_cell,
                                                                           LC_to_name = LC_to_name,
                                                                           LC_from_name = LC_from_name,
                                                                           total_conversion = total_conversion)

        }
      }
    }
  }

  updated_LC_deltas_cell_df <- as.data.frame(t(updated_LC_deltas_cell))

  updated_LC_map_cells <- list(ref_map_cells = updated_assigned_ref_map_cells,
                               agg_ref_map_cell = updated_agg_ref_map_cell,
                               LC_deltas_cell = updated_LC_deltas_cell_df)

  return(updated_LC_map_cells)
}

#' Get a data frame of candidate fine-scale cells for land cover allocation
#'
#' Fine-scale cells are selected for allocation if they contain the land cover
#'   class that is being converted to a different class.
#'
#' @inheritParams assignRefMapCells
#' @param LC_from_name Name of the land cover class that is being converted to
#'   `LC_to_name`.
#' @param coarse_ID Identification number of the coarse-scale cell within which
#'   `LC_to_name` has increased.
#'
#' @return Data frame of fine-scale cells that contain `LC_from_name`.
getCellsForAllocation <- function(ref_map_df,
                                  LC_from_name,
                                  coarse_ID) {

  cells_for_allocation <- ref_map_df[which(ref_map_df[ , LC_from_name] > 0 &
                                             ref_map_df[ , "coarse_ID"] == coarse_ID), ]

  return(cells_for_allocation)
}

#' Sort cells before land cover allocation
#'
#' @param cells_for_allocation Data frame of fine-scale cells selected to
#'   receive a given land cover class.
#' @inheritParams downscaleLC
#'
#' @return Data frame of fine-scale cells ordered from highest to lowest kernel
#'   density. Cells with a kernel density value of zero are randomly sorted at
#'   the end of the data frame.
sortCellsForAllocation <- function(cells_for_allocation,
                                   random_seed) {

  if (any(cells_for_allocation$kernel_density > 0) & any(cells_for_allocation$kernel == 0)) {
    cells_for_allocation_kd_not_zero <- getCellsForAllocationKdNotZero(cells_for_allocation = cells_for_allocation)
    cells_for_allocation_kd_zero <- getCellsForAllocationKdZero(cells_for_allocation = cells_for_allocation,
                                                                random_seed = random_seed)
    cells_for_allocation_sorted <- rbind(cells_for_allocation_kd_not_zero,
                                         cells_for_allocation_kd_zero)

  } else if (any(cells_for_allocation$kernel_density > 0) & !any(cells_for_allocation$kernel == 0)) {
    cells_for_allocation_sorted <- getCellsForAllocationKdNotZero(cells_for_allocation = cells_for_allocation)

  } else if (!any(cells_for_allocation$kernel_density > 0) & any(cells_for_allocation$kernel == 0)) {
    cells_for_allocation_sorted <- getCellsForAllocationKdZero(cells_for_allocation = cells_for_allocation,
                                                               random_seed = random_seed)

  }

  return(cells_for_allocation_sorted)
}

#' Return a data frame of fine-scale cells with kernel density greater than 0
#'
#' @inheritParams sortCellsForAllocation
#'
#' @return Data frame of fine-scale cells with kernel density greater than 0,
#'   sorted from highest to lowest kernel density.
getCellsForAllocationKdNotZero <- function(cells_for_allocation) {

  cells_for_allocation_kd_not_zero <- cells_for_allocation[cells_for_allocation$kernel_density > 0, ]
  cells_for_allocation_kd_not_zero_sorted <- sortKernelDensities(kernel_density_df = cells_for_allocation_kd_not_zero)

  return(cells_for_allocation_kd_not_zero_sorted)
}

#' Return a data frame of fine-scale cells with kernel density equal to zero
#'
#' @inheritParams sortCellsForAllocation
#' @inheritParams downscaleLC
#'
#' @return Data frame of fine-scale cells with kernel density equal to 0 that
#'   have been randomly sorted.
getCellsForAllocationKdZero <- function(cells_for_allocation,
                                        random_seed) {

  cells_for_allocation_kd_zero <- cells_for_allocation[cells_for_allocation$kernel_density == 0, ]
  cells_for_allocation_kd_zero_random <- randomiseDataFrame(input_df = cells_for_allocation_kd_zero,
                                                            random_seed = random_seed)

  return(cells_for_allocation_kd_zero_random)
}

#' Calculate actual conversion areas for a set of grid cells
#'
#' For each grid cell, the actual conversion from a decreasing land cover class
#'   to an increasing land cover class is the minimum of the area of the
#'   decreasing land cover class in that cell and the remaining area of land to
#'   be converted within the coarse-scale cell.
#'
#' @inheritParams sortCellsForAllocation
#' @inheritParams getCellsForAllocation
#' @param LC_conversion_area Remaining area of land in the coarse-scale cell to
#'   be converted from `LC_from_name` (decreasing land cover class) to
#'   `LC_to_name` (increasing land cover class).
#'
#' @return Data frame of fine-scale cells with an additional column named
#'   `actual_conversion` that contains the actual conversion areas for each grid
#'   cell.
getActualConversions <- function(cells_for_allocation,
                                 LC_from_name,
                                 LC_conversion_area,
                                 stochasticity,
                                 random_seed) {

  cells_for_allocation$actual_conversion <- 0
  LC_conversion_area_remaining <- LC_conversion_area
  
  # Set whether each cell is converted to a new LC class or not
  set.seed(random_seed)
  cells_for_allocation$success <- rbinom(n = nrow(cells_for_allocation),
                                         size = 1,
                                         prob = stochasticity)

  for (m in 1:nrow(cells_for_allocation)) {
    
    # Only convert land cover in this cell if the trial above was successful, 
    # i.e. success = 1
    if (cells_for_allocation$success[m] == 1) {
      
      cells_for_allocation$actual_conversion[m] <- min(cells_for_allocation[m, LC_from_name],
                                                       LC_conversion_area_remaining)
      
      LC_conversion_area_remaining <- LC_conversion_area_remaining - cells_for_allocation$actual_conversion[m]
      
      if (round(LC_conversion_area_remaining, 8) == 0) {
        break
      }
    }
    
  }
  
  return(cells_for_allocation)
}

#' Update reference map with land cover conversion values
#'
#' Updates a reference map with the actual land cover conversion areas for one
#'   timestep and land cover class.
#'
#' @inheritParams assignRefMapCells
#' @param LC_conversion_df Data frame with one column for actual land cover
#'   conversion areas and a second with reference map cell IDs. Output from the
#'   `getLCConversions` function.
#' @inheritParams getCellsForAllocation
#' @param LC_to_name Name of the land cover class that is increasing in the
#'   coarse-scale cell.
#'
#' @return Reference map data frame with updated land cover areas in the cells
#'   specified in the `LC_conversion_df` data frame.
updateRefMapWithLCConversions <- function(ref_map_df,
                                          LC_conversion_df,
                                          LC_from_name,
                                          LC_to_name) {

  updated_ref_map_df <- ref_map_df
  LC_conversion_df_increase <- LC_conversion_df[LC_conversion_df$actual_conversion > 0, ]
  
  if (nrow(LC_conversion_df_increase) > 0) {
    for (i in 1:nrow(LC_conversion_df_increase)) {
      ref_ID <- LC_conversion_df_increase[i, "ref_ID"]
      actual_conversion <- LC_conversion_df_increase[i, "actual_conversion"]
      ref_map_cell <- updated_ref_map_df[updated_ref_map_df$ref_ID == ref_ID, ]
      
      # Update LCs in this cell
      updated_ref_map_df[updated_ref_map_df$ref_ID == ref_ID, ] <- updateOneRefMapCellWithLCConversions(ref_map_cell,
                                                                                                        LC_to_name,
                                                                                                        LC_from_name,
                                                                                                        actual_conversion)
    }
  }

  return(updated_ref_map_df)
}

#' Update one reference map cell with land cover conversion areas
#'
#' Updates one cell from a reference map with land cover conversion areas from
#'   the conversion of one land cover class to another.
#'
#' @param ref_map_cell One row from a reference map data frame, which is
#'   equivalent to one grid cell.
#' @inheritParams updateRefMapWithLCConversions
#' @param actual_conversion The actual area of land cover to be converted from
#'   the decreasing land cover (`LC_from_name`) to the increasing land cover
#'   (`LC_to_name`) in this reference map cell.
#'
#' @return A one row data frame with updated land cover areas.
updateOneRefMapCellWithLCConversions <- function(ref_map_cell,
                                                 LC_to_name,
                                                 LC_from_name,
                                                 actual_conversion) {

  updated_ref_map_cell <- ref_map_cell

  # Update area of the increasing LC
  current_LC_to_area <-  updated_ref_map_cell[ , LC_to_name]
  new_LC_to_area <- current_LC_to_area + actual_conversion
  updated_ref_map_cell[, LC_to_name] <- new_LC_to_area

  # Update area of the decreasing LC
  current_LC_from_area <-  updated_ref_map_cell[ , LC_from_name]
  new_LC_from_area <- current_LC_from_area - actual_conversion
  updated_ref_map_cell[ , LC_from_name] <- new_LC_from_area

  return(updated_ref_map_cell)
}

# Update one aggregated reference map cell with land cover conversions
updateOneAggRefMapCellWithLCConversions <- function(agg_ref_map_cell,
                                                    total_conversion,
                                                    LC_from_name,
                                                    LC_to_name) {

  agg_ref_map_cell_updated <- agg_ref_map_cell

  # Add total conversion to increasing LC
  agg_ref_map_cell_updated[ , LC_to_name] <- agg_ref_map_cell[ , LC_to_name] + total_conversion

  # Substract total conversion from decresing LC
  agg_ref_map_cell_updated[ , LC_from_name] <- agg_ref_map_cell[ , LC_from_name] - total_conversion

  return(agg_ref_map_cell_updated)
}

# Update one LC deltas cell with land cover conversions
updateOneLCDeltasCellWithLCConversions <- function(LC_deltas_cell,
                                                   LC_to_name,
                                                   LC_from_name,
                                                   total_conversion) {

  updated_LC_deltas_cell <- LC_deltas_cell

  # Update LC_to_delta in this for loop and in data frame
  LC_to_delta <-  updated_LC_deltas_cell[LC_to_name]
  updated_LC_deltas_cell[LC_to_name] <- updateLCToDelta(LC_to_delta,
                                                           total_conversion)

  # Update LC_from_delta in data frame
  LC_from_delta <- LC_deltas_cell[LC_from_name]
  updated_LC_deltas_cell[LC_from_name] <- updateLCFromDelta(LC_from_delta,
                                                               total_conversion)

  return(updated_LC_deltas_cell)
}

#' Update land cover change (delta) area of an increasing land cover class
#'
#' Updates the land cover delta value of an increasing land cover class, by
#'   subtracting the total increase of that land cover within one coarse-scale
#'   cell from the initial delta value.
#'
#' @param LC_to_delta Initial delta value for the increasing land cover class.
#' @param total_conversion The total area of land converted to the given land
#'   cover class.
#'
#' @return The new land cover delta value for one land cover class.
updateLCToDelta <- function(LC_to_delta,
                            total_conversion) {

  LC_to_delta_updated <- LC_to_delta - total_conversion
  LC_to_delta_updated_rounded <- round(LC_to_delta_updated,
                                       8)

  return(LC_to_delta_updated_rounded)
}

#' Update land cover change (delta) area of a decreasing land cover class
#'
#' Updates the land cover delta value of a decreasing land cover class, by
#'   adding the total decrease of that land cover within one coarse-scale cell
#'   to the initial delta value.
#'
#' @param LC_from_delta Initial delta value for the decreasing land cover class.
#' @inheritParams updateLCToDelta
#'
#' @return The new land cover delta value for one land cover class.
updateLCFromDelta <- function(LC_from_delta,
                              total_conversion) {

  LC_from_delta_updated <- LC_from_delta + total_conversion
  LC_from_delta_updated_rounded <- round(LC_from_delta_updated,
                                         8)

  return(LC_from_delta_updated_rounded)
}
