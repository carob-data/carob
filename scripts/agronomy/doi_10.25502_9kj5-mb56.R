# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"
N2Africa agronomy trials harvest - Uganda, 2016, II

On-farm trial data from 23 climbing bean farms in Kapchorwa and Kanungu
districts, Uganda (2016), collected as part of N2Africa. Two related
measurements are included: (1) canopy light interception, measured with a
light sensor across four transects per farm, once before and once after
pruning; and (2) plot-level grain harvest weights, for up to 6 plots per farm, comparing local and
improved bean varieties grown side-by-side (the specific plot each variety
was grown on is not identified in the data). A smaller shaded/least_shaded
harvest subsample was also taken within some plots, to relate light
interception to yield loss from shading. Only 5 of the 23 farms have
complete harvest weights; one farm's crop failed entirely due to drought,
and free-text notes for several others describe drought, pest (pod borer),
hail, and disease (halo blight) damage."
  

issues <- "
	UGKAN-CBBISC -04 plot 2 has width=2 m and n_rows=2 (vs 6 m and 12 elsewhere), giving 24,000 kg/ha yield; UGKAN-CBBISC - 02 plot 1 has width=50 m (36.7 kg/ha); kept as reported.
	Local and improved varieties were grown on the same farm, but plots cannot be linked to individual varieties.
	farm_id 'Ug' is truncated in the source file.
"

notes <- "
	Crop inferred as common bean from dataset title, CBBISC farm codes, and sole_climbing_beans_in_experiment_this_farm.
	Set yield = 0 for all 10 farms with documented complete drought failure; kept one farm-level row for farms without plot harvest data.
	Only before-pruning canopy light interception (frac_int_radiation) is used because pruning occurred after harvest.
	Placeholder 1999 harvest dates (e.g. 1-Jan-99) set to NA.
	Coordinates are district centroids (Kapchorwa, Kanungu; geo_from_source = FALSE) because sector_ward entries mix place names.
	Missing: planting_date, yield_moisture, and fertilizer rates are not reported in the dataset.
	Not processed: shaded/least-shaded harvest subsamples and post-pruning light readings.
"

  uri <- "doi:10.25502/9kj5-mb56"
  group <- "agronomy"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "none",
		response_vars = "yield;frac_int_radiation",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-07-14",
		carob_completion = 50,
		carob_effort = 4
  )
  
  f1 <- ff[basename(ff) == "data_table.csv"]
  
  r1 <- read.csv(f1)
  
  ### light_interception: below_canopy_reading vs. the transect's outside_canopy
  ### reference reading, averaged across all no-pruning transect locations
  below_cols <- grep("^below_canopy_reading_location_.*_no_pruning_mmol_m2_s$", names(r1), value = TRUE)
  transect_num <- as.integer(sub(".*_transect_(\\d+)_no_pruning.*", "\\1", below_cols))
  outside_cols <- paste0("measurement_outside_canopy_transect_", transect_num, "_no_pruning_mmol_m2_s")
  
  below_mat <- as.matrix(r1[, below_cols])
  outside_mat <- as.matrix(r1[, outside_cols])
  interception_mat <- 1 - (below_mat / outside_mat)
  colnames(interception_mat) <- gsub("below_canopy_reading_|_no_pruning_mmol_m2_s", "", colnames(interception_mat))

  light_interception <- rowMeans(interception_mat, na.rm = TRUE)
  light_interception[is.nan(light_interception)] <- NA
    
  ### Parse free-text harvest observations into standard fields (farm-level)
  obs_text <- r1$observations_during_after_harvest
  obs_text[obs_text == "#NAME?"] <- NA
 
  d1 <- data.frame(
      farm_id = r1$farm_id,
      country = "Uganda",
      adm2 = carobiner::fix_name(r1$lga_district_woreda, "title"),
      location = carobiner::fix_name(r1$sector_ward, "title"), # this may contain adm3, but also village and other adm levels
      harvest_date = as.character(as.Date(r1$date_of_final_harvest_whole_n2a_field_date, format = "%d-%b-%y")),
	  frac_int_radiation = light_interception,
	  drought_stress = ifelse(grepl("drought", obs_text, ignore.case = TRUE), "severe", NA_character_),
	  disease = ifelse(grepl("blight", obs_text, ignore.case = TRUE), "halo blight", NA_character_),
	  pest_species = ifelse(grepl("pod borer", obs_text, ignore.case = TRUE), "pod borer", NA_character_),
	  season_constraint = ifelse(grepl("hilstorm|hailstorm", obs_text, ignore.case = TRUE), "hail", NA_character_),
	  ### variety type, inferred from sole_climbing_beans_in_experiment_this_farm
	  ### they all become "local;improved" --- not very helpful
	  variety_type = ifelse(
			grepl("local", r1$sole_climbing_beans_in_experiment_this_farm) & grepl("improved", r1$sole_climbing_beans_in_experiment_this_farm), "local;improved",
			ifelse(grepl("improved", r1$sole_climbing_beans_in_experiment_this_farm), "improved",
			ifelse(grepl("local", r1$sole_climbing_beans_in_experiment_this_farm), "local", NA))
		)
	)
  
  ### Reshape plot-level harvest data - one row per farm x plot
  plot_data <- do.call(rbind, lapply(1:6, function(i) {
    ## plot 3's row-count column is missing its number in the raw data
    n_rows_col <- if (i == 3) "number_of_rows_crop_1_plot__nr" else paste0("number_of_rows_crop_1_plot_", i, "_nr")
    
    
    data.frame(
      farm_id = r1$farm_id,
      plot_id = as.character(i),
      grain_weight_kg = r1[[paste0("grain_weight_crop_1_plot_", i, "_kg")]],
      width_m = r1[[paste0("width_of_harvested_plot_crop_1_plot_", i, "_m")]],
      n_rows = r1[[n_rows_col]],
      row_spacing_cm = r1[[paste0("row_spacing_crop_1_plot_", i, "_cm")]],
      plant_spacing_cm = r1[[paste0("plant_spacing_crop_1_plot_", i, "_cm")]],
      no_plants_hole = r1[[paste0("no_plants_hole_crop_1_plot_", i, "_nr")]]

    ## least/most shaded harvest subsample - only plots 1-4 have these columns
	  #least_shaded_kg  = ifelse(i <= 4, r1[[paste0("grain_weight_net_harvest_area_least_shaded_plot", i, "_kg")]], NA),
	  #least_shaded_len = ifelse(i <= 4, r1[[paste0("row_length_net_harvest_area_least_shaded_plot", i, "_m")]], NA),
	  #least_shaded_rows= ifelse(i <= 4, r1[[paste0("number_of_rows_net_harvest_area_least_shaded_plot", i, "_nr")]], NA),
	  #most_shaded_kg  = ifelse(i <= 4, r1[[paste0("grain_weight_net_harvest_area_most_shaded_plot", i)]], NA),
	  #most_shaded_len = ifelse(i <= 4, r1[[paste0("row_length_net_harvest_area_most_shaded_plot", i)]], NA),
	  #most_shaded_rows= ifelse(i <= 4, r1[[paste0("number_of_rows_net_harvest_area_most_shaded_plot", i)]], NA)
    )
  }))
  
  ## harvested plot area (m2) and yield (kg/ha) - see ISSUES for the formula and its source
  plot_data$area_m2 <- plot_data$width_m * (plot_data$n_rows * plot_data$row_spacing_cm / 100)
  plot_data$yield <- (plot_data$grain_weight_kg / plot_data$area_m2) * 10000
  
  ## suggested new terms: yield from the shaded-subsample harvest zones
 # plot_data$area_least_shaded_m2 <- plot_data$least_shaded_len * (plot_data$least_shaded_rows * plot_data$row_spacing_cm / 100)
 # plot_data$yield_least_shaded <- (plot_data$least_shaded_kg / plot_data$area_least_shaded_m2) * 10000
 # plot_data$area_most_shaded_m2 <- plot_data$most_shaded_len * (plot_data$most_shaded_rows * plot_data$row_spacing_cm / 100)
 # plot_data$yield_most_shaded <- (plot_data$most_shaded_kg / plot_data$area_most_shaded_m2) * 10000
  
  ## documented total crop failure due to drought -> yield = 0 on plot 1
  drought_failed <- r1$farm_id[grepl("no harvest|nothing harvested", obs_text, ignore.case = TRUE)]
  plot_data$yield[plot_data$farm_id %in% drought_failed & plot_data$plot_id == "1"] <- 0
  plot_data$plant_density <- (plot_data$no_plants_hole / (plot_data$row_spacing_cm/100 * plot_data$plant_spacing_cm/100)) * 10000

  # keep measured plots plus plot 1 for farms with only farm-level light interception or total drought failure
  keep <- !is.na(plot_data$yield) | !is.na(plot_data$area_m2) | plot_data$plot_id == "1"
  d2 <- data.frame(
      farm_id = plot_data$farm_id[keep],
      plot_id = plot_data$plot_id[keep],
      yield = plot_data$yield[keep],
      plot_area = plot_data$area_m2[keep],
      plant_density = plot_data$plant_density[keep]
  )
  
  ### Merge farm-level info into the plot-level table
  d <- merge(d2, d1, by = "farm_id", all.x = TRUE)
  
  ## any harvest date parsing to year 1999 is implausible for a 2016 trial -
  ## treat all as the same placeholder/entry-error pattern, not just "1-Jan-99"
  ## (also seen as e.g. "1999-08-05", "1999-08-03")
  d$harvest_date[grepl("^1999-", d$harvest_date)] <- NA
  
  ### District-level coordinates (sub-county names too inconsistent to geocode
  ### reliably). 
  ### RH: I do not agree, you can find at least some of them with Google Maps 
  ### but I am not sure if it is worth the effort for these data

  ### Values obtained via:
  ###   carobiner::geocode(country = "Uganda", location = "Kapchorwa")$put
  ###   carobiner::geocode(country = "Uganda", location = "Kanungu")$put.
  geo <- data.frame(
    adm2 = c("Kapchorwa", "Kanungu"),
    longitude = c(34.3962, 29.7143),
    latitude = c(1.3311, -0.7064)
  )
  
  d <- merge(d, geo, by = "adm2", all.x = TRUE)
  d$geo_from_source <- FALSE
  
  d$trial_id <- d$farm_id
  d$farm_id <- NULL
  d$on_farm <- TRUE
  d$is_survey <- FALSE
  d$irrigated <- NA
  d$crop <- "common bean"
  d$yield_part <- "seed"
  d$yield_isfresh <- NA

  carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
