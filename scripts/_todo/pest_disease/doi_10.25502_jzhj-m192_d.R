# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the tagged plant within the damage class (1 to 20)
# damage_class: fall armyworm damage class of the leaves ("0%", "1-25%", "26-50%", "51-75%", ">75%", or "control")
# yield_estimated: yield estimated by the authors from the number of kernels per cob (kg/ha)
# kernels_ear: number of kernels per ear
# kernel_rows: number of kernel rows per ear
# kernels_per_row: number of kernels per row
# ear_length: length of the ear (cm)
# ear_width: diameter of the ear (cm)

carob_script <- function(path) {

"
Don’t panic, maize plants can compensate significant damage by the Fall Armyworm and recover under optimum crop production conditions

Assessing how maize plants damage at different injury levels can recover and reproduce
"

issues <- "
	Grain was only weighed in the first experiment; in the others only the authors' estimate is available.
	The authors' estimate (yield_estimated) is about 15% higher than the yield from the weighed grain.
	The unit of the length and width of the ears is not given; it is assumed to be cm.
	The scale of the stem borer damage (0 to 90) is not described; it is assumed to be a percentage.
	The dates of the weekly damage observations are not in the dataset.
"

notes <- "
	Missing: yield_moisture, harvest_date
	Each record is a tagged plant; the weekly observations of leaf damage are in the long table (see order).
	yield is the grain weight per plant (Yield, g) times 40,000 plants per ha; only for the first experiment.
	yield_estimated is t_h_kernel_factor (kernels per ear times 13.3 or 10.9) from doi:10.1093/jee/toae235.
	Spacing, fertilizer and insecticide are from doi:10.1093/jee/toae235.
	N, P and K are for 11 g NPK 20-10-10 and 11 g urea per plant.
	The grain weight of ID 5 is 0 without other ear data; the yield was set to NA.
	The size of the ears is NA for plants without kernels.
	The longitude of ID 131, 213 and 315 was a typing error; it was replaced by 11.46291.
	The first and fourth experiment have no coordinates; those of the IITA station are used.
	Not processed: Average, which is computed from the observations.
	Not processed: g_ha, Grain_yield, Number_of_ears, Conver_sample_area_to_ha and Kernel_size, steps of the estimate.
"

	uri <- "doi:10.25502/jzhj-m192/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = NA, minor = NA,
		data_organization = "IITA",
		publication = "doi:10.1093/jee/toae235",
		project = "Coordinating elucidation of science and effectiveness of Local Innovations for Managing Fall armyworm in Africa",
		design = "4 seasons; 20 tagged plants in each of 5 classes of fall armyworm damage and in a control with insecticide",
		data_type = "on-station experiment",
		treatment_vars = "damage_class;insecticide_product",
		response_vars = "yield;yield_estimated;plant_height;pest_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "plant-recovery-from-faw-damage_complete-data-set-kf.csv"]
	r <- read.csv(f, fileEncoding = "latin1")
	# the file has empty rows at the end
	r <- r[!(is.na(r$Experiment) | trimws(r$Experiment) == ""), ]

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = trimws(r$Experiment),
		country = "Cameroon",
		adm1 = "Centre",
		adm2 = "Mfoundi",
		location = "Nkolbisson",
		latitude = r$Lat,
		longitude = r$Long,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		planting_date = as.character(as.Date(r$Sowing_date, "%d/%m/%Y")),
		season = ifelse(grepl("Rainy", r$Season), "wet", "dry"),
		crop = "maize",
		variety = "ACR 06 TZL COMP4C4F2",
		treatment = trimws(r$Scale),
		plant_number = r$Plant,
		plant_height = r$Plant_height,
		yield = r$Yield * 40,
		yield_estimated = r$t_h_kernel_factor,
		seed_weight = r$Weight_per_grain * 1000,
		kernels_ear = r$Num_of_kernels_per_cob,
		kernel_rows = r$Num_of_Rows_per_cob,
		kernels_per_row = r$Num_of_kernel_per_row,
		ear_length = r$Cob_length,
		ear_width = r$Cob_Width,
		yield_part = "grain",
		on_farm = FALSE,
		is_survey = FALSE,
		stress = "pests"
	)

	# the height is in another column for the second experiment
	i <- is.na(d$plant_height)
	d$plant_height[i] <- r$Plant_height.1[i]

	# ID 5 has a grain weight of 0 while the other ear data are missing
	d$yield[which(d$yield == 0)] <- NA

	d$ear_length[which(d$ear_length == 0)] <- NA
	d$ear_width[which(d$ear_width == 0)] <- NA

	d$longitude[r$ID %in% c(131, 213, 315)] <- 11.46291
	i <- is.na(d$latitude)
	d$latitude[i] <- 3.86318
	d$longitude[i] <- 11.46177
	d$geo_from_source[i] <- FALSE
	d$geo_uncertainty <- ifelse(i, 1000, NA)
	d$geo_source <- ifelse(i, "IITA station at Nkolbisson", NA)

	damage <- c("One (0%)" = "0%", "Two (1-25%)" = "1-25%", "Three (26-50%)" = "26-50%",
		"Four (51-75%)" = "51-75%", "Five (>75%)" = ">75%", "Control" = "control")
	d$damage_class <- damage[d$treatment]

	# from doi:10.1093/jee/toae235
	control <- d$treatment == "Control"
	d$insecticide_used <- control
	d$insecticide_product <- ifelse(control, "emamectin benzoate", "none")
	d$row_spacing <- 50
	d$plant_spacing <- 50
	d$plant_density <- 40000
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "NPK;urea"
	# 11 g per plant is 440 kg/ha
	d$N_fertilizer <- 440 * 0.20 + 440 * 0.46
	d$P_fertilizer <- 440 * 0.10 / 2.29
	d$K_fertilizer <- 440 * 0.10 / 1.2051
	d$irrigated <- FALSE

	dd <- vector("list", 8)
	for (i in 1:8) {
		dd[[i]] <- data.frame(record_id = d$record_id, order = i,
			pest_species = "Spodoptera frugiperda", pest_severity = r[[paste0("Observation", i)]])
	}
	dd <- do.call(rbind, dd)
	dd <- carobiner::bindr(dd, data.frame(record_id = d$record_id, pest_species = "stem borer", pest_severity = r$SB_damage))
	dd <- dd[!is.na(dd$pest_severity), ]
	dd$pest_severity <- as.character(dd$pest_severity)
	dd$severity_scale <- "0-100"

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
