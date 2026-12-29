#' Combine data with multiple records for unique tows
#'
#' Combine catch data by `trawl_id` for data pulled using the
#' pull_catch function. Generally, only a single tow is returned
#' by species and in those instances this function is not needed.
#' For example, if data are pulled with all sample_types included,
#' then there will often be data from the same `trawl_id` included
#' as multiple records. In these instances, this function allows
#' for the sample data to be combined for each unique `trawl_id`.
#' This also occurs if cryptic species pairs are all returned
#' (e.g., rougheye rockfish and blackspotted rockfish)
#'
#' @inheritParams pull_catch
#' @param data A data frame of catches obtained by using [pull_catch()].
#' @param single_species TRUE/FALSE Logical that indicates whether data should be
#' grouped by `trawl_id` alone (TRUE, e.g., rougheye rockfish and blackspotted rockfish)
#' or data should be grouped by `common name` and `trawl_id` (FALSE).
#'
#' @author Chantel Wetzel
#' @export
#' @family helper function
#'
#' @importFrom dplyr group_by reframe
#'
#'
#'
combine_tows <- function(
  data,
  dir = NULL,
  single_species = TRUE,
  verbose = TRUE
) {
  check_dir(dir = dir, verbose = verbose)

  if (!"total_catch_numbers" %in% colnames(data)) {
    cli::cli_abort(
      "The data object needs to be a data frame of pulled catches from the `pull_catch` function."
    )
  }

  original_colname <- colnames(data)
  colnames(data) <- tolower(colnames(data))

  find <- grep("trawl_id", colnames(data), ignore.case = TRUE)
  n_id <- table(data[, find])
  if (all(n_id == 1)) {
    cli::cli_abort(
      "All trawl_ids are unique and there is no need to combine data."
    )
  }
  # partition_to_keep <- c("NA", NA, "Large", "Small", "Unspecified", "YOY")

  if (single_species) {
    catch <- data |>
      # dplyr::filter(partition%in% partition_to_keep) |>
      dplyr::group_by(trawl_id) |>
      dplyr::mutate(
        common_name = paste0(common_name, collapse = "_"),
        scientific_name = paste0(scientific_name, collapse = "_"),
        total_catch_numbers = sum(total_catch_numbers, na.rm = TRUE),
        total_catch_wt_kg = sum(total_catch_wt_kg, na.rm = TRUE),
        subsample_count = sum(subsample_count, na.rm = TRUE),
        subsample_wt_kg = sum(subsample_wt_kg, na.rm = TRUE),
        cpue_kg_per_ha_der = sum(cpue_kg_per_ha_der, na.rm = TRUE),
        cpue_kg_km2 = sum(cpue_kg_km2, na.rm = TRUE),
        partition_sample_types = paste0(partition_sample_types, collapse = "_")
        # partition = paste0(partition, collapse = "_")
      ) |>
      dplyr::distinct(trawl_id, .keep_all = TRUE)
  } else {
    catch <- data |>
      # dplyr::filter(partition %in% partition_to_keep) |>
      dplyr::group_by(common_name, trawl_id) |>
      dplyr::mutate(
        total_catch_numbers = sum(total_catch_numbers),
        na.rm = TRUE,
        total_catch_wt_kg = sum(total_catch_wt_kg, na.rm = TRUE),
        subsample_count = sum(subsample_count, na.rm = TRUE),
        subsample_wt_kg = sum(subsample_wt_kg, na.rm = TRUE),
        cpue_kg_per_ha_der = sum(cpue_kg_per_ha_der, na.rm = TRUE),
        cpue_kg_km2 = sum(cpue_kg_km2, na.rm = TRUE),
        partition_sample_types = paste0(partition_sample_types, collapse = "_") # ,
        # partition = paste0(partition, collapse = "_")
      ) |>
      dplyr::distinct(trawl_id, .keep_all = TRUE)
  }

  catch <- as.data.frame(catch)

  sp <- unique(data$common_name)
  if (length(sp) > 1) {
    sp <- "multispecies"
  }
  survey <- unique(data$project)

  colnames(catch) <- original_colname
  if (!is.null(dir)) {
    save(
      catch,
      file = file.path(
        dir,
        paste0(
          "combined_catch_data_",
          sp,
          "_",
          survey,
          "_",
          Sys.Date(),
          ".rdata"
        )
      )
    )
  }

  return(catch)
}
