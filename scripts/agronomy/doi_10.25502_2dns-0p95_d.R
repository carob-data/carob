# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
EiA, Sasakawa Africa Association (SAA) Nigeria Use Case, Nutrient Omission Trials (NOTs) for Maize in Benue State, Nigeria

The objective of the EiA SAA Nigeria Use Case is to combine 3 fertilizer recommendation tools (AKILIMO for cassava, Nutrient Expert (NE) for maize and Rice Advice for rice) in one interface. Following the request of the “demand partner” Sasakwa Africa Association (SAA), Nigeria, the decision support tools (DSTs) for fertilizer will be combined with advice on the planting or sowing windows.
"

issues <- "
	Applied N, P, and K rates for fertilized omission treatments (PK, NK, NP, NPK, hNPK) are not reported in the files (left NA; omitted nutrients set to 0).
"

notes <- "
	Soil total N (%) converted to mg/kg, EC from uS/cm to mS/cm, exchangeable cations from cmol+/kg to mg/kg, and Mehlich P mapped to soil_P (var_meta method = Mehlich).
	Grain yield is adjusted to 14% moisture; fwy_residue is fresh stalk field weight per ha, dmy_residue is dry stalk yield (StalkYield_kg_per_ha_C), and harvest_index converted from fraction to %.
	Flowering-stage pest severity ratings (stem borer, fall armyworm, termites; 1-5 scale) are stored in the long table.
	Previous-season crops (E1) are mapped to previous_crop (and crop_rotation when under rotation); Field_Drainage_E1 mapped to soil_drainage.
	NOT PROCESSED: GrainMoisture_perc_E7 (yield already standardized to 14%), previous-season E1 fertilizer/OM/typical-yield/rating columns, flowering-stage lodging/grazing/fire/theft ratings.
"

	uri <- "doi:10.25502/2dns-0p95/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; BUK",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "treatment;variety_type",
		response_vars = "yield;fwy_residue;dmy_residue;harvest_index;plant_density;pest_severity;weed_severity;disease_severity",
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-08-30",
		carob_completion = 100,
		carob_effort = 3
	)

	f1 <- ff[basename(ff) == "rawdata_soil.csv"]
	f2 <- ff[basename(ff) == "rawdata_yield.csv"]
	f3 <- ff[basename(ff) == "rawadata_field_mgt.csv"]
	f4 <- ff[basename(ff) == "rawdata_previous_field_mgt_hist.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)

	# drop trailing blank row in field management file
	r3 <- r3[!is.na(r3$Plot_ID) & trimws(r3$Plot_ID) != "", ]

	d1 <- data.frame(
		country = r1$country,
		field_id = r1$Field_ID,
		plot_id = r1$Plot_ID,
		hhid = r1$HHID,
		latitude = r1$latitude_North,
		longitude = r1$longitude_East,
		elevation = r1$altitude_m,
		geo_uncertainty = r1$precision_m,
		treatment = r1$Trt,
		variety_type = r1$Variety,
		sample_id = r1$Sample_ID,
		soil_pH = r1$pH_H20_.1.2.5.,
		soil_EC = r1$EC_Us_cm / 1000,
		soil_SOC = r1$OC,
		soil_N_total = r1$N * 10000,
		soil_P = r1$Meh_P_ppm,
		soil_sand = r1$Sand,
		soil_clay = r1$Clay,
		soil_silt = r1$Silt,
		soil_Ca = r1$Ca_cmol_kg * 200.4,
		soil_Mg = r1$Mg_cmol_kg * 121.53,
		soil_K = r1$K_cmol_kg * 391.02,
		soil_Na = r1$Na_cmol_kg * 229.90,
		soil_ex_acidity = r1$Exch_Acidity_cmol_kg,
		soil_ECEC = r1$ECEC_cmol_kg,
		soil_Zn = r1$Zn_ppm,
		soil_Cu = r1$Cu_ppm,
		soil_Mn = r1$Mn_ppm,
		soil_Fe = r1$Fe_ppm
	)

	d2 <- data.frame(
		country = r2$country,
		field_id = r2$Field_ID,
		plot_id = r2$Plot_ID,
		hhid = r2$HHID,
		treatment = r2$Trt,
		variety_type = r2$Variety,
		harvest_date = as.character(as.Date(r2$HarvestDate_E6, format = "%m/%d/%Y")),
		plot_area = r2$plot_size,
		yield = r2$GrainYield_kg_per_ha_C,
		yield_moisture = 14, # Grain yield (kg/ha) @ 14% moisture content
		fwy_residue = r2$Weightkg_Stalks_Per_Plot_E6 / r2$plot_size * 10000,
		dmy_residue = r2$StalkYield_kg_per_ha_C,
		harvest_index = r2$Harvest_Index_C * 100,
		plant_density = r2$plant_population_per_ha_C
	)

	# join non-empty date strings (MM/DD/YYYY) or text/numeric entries across split/weeding columns
	comb_dates <- function(v) {
		out <- apply(v, 1, function(x) {
			x <- trimws(as.character(x))
			x <- x[!is.na(x) & x != ""]
			if (length(x) == 0) return(NA_character_)
			paste(as.character(as.Date(x, format = "%m/%d/%Y")), collapse = "; ")
		})
		out
	}

	comb_vals <- function(v, sep = "; ") {
		out <- apply(v, 1, function(x) {
			x <- trimws(as.character(x))
			x <- x[!is.na(x) & x != ""]
			if (length(x) == 0) return(NA_character_)
			paste(x, collapse = sep)
		})
		out
	}

	d3 <- data.frame(
		country = r3$country,
		field_id = r3$Field_ID,
		plot_id = r3$Plot_ID,
		hhid = r3$HHID,
		treatment = r3$Trt,
		variety_type = r3$Variety,
		planting_date = as.character(as.Date(r3$BasalFertApplica_plantingDate_E2, format = "%m/%d/%Y")),
		drought_stress = as.character(r3$Monitoring_flowering_stage_rateDrought_E5),
		flood_stress = as.character(r3$Monitoring_flowering_stage_rateWaterLogging_E5),
		weed_severity = as.character(r3$Monitoring_flowering_stage_rateWeeds_E5),
		disease_severity = as.character(r3$Monitoring_flowering_stage_rateOtherDisease_E5),
		severity_scale = "1-5",
		weeding_times = as.integer(r3$nrWeeding_E5),
		fertilizer_date = comb_dates(r3[, grep("Date_of_.*fertilizer_appliction", names(r3))]),
		fertilizer_dap = comb_vals(r3[, grep("Days_to_.*_fert_app", names(r3))], sep = ";"),
		weeding_dates = comb_dates(r3[, grep("weedingDetails_dateWeeding", names(r3))]),
		weeding_method = tolower(comb_vals(r3[, grep("weedingDetails_weedingMethod", names(r3))]))
	)

	# pest-specific severity ratings at flowering stage (1-5 scale) -> long table
	mon_date <- as.character(as.Date(r3$Date_of_montoring_flowering_stage_E5, format = "%d/%m/%Y"))
	d3_pests <- data.frame(
		country = rep(r3$country, 4),
		field_id = rep(r3$Field_ID, 4),
		plot_id = rep(r3$Plot_ID, 4),
		hhid = rep(r3$HHID, 4),
		treatment = rep(r3$Trt, 4),
		variety_type = rep(r3$Variety, 4),
		date = rep(mon_date, 4),
		growth_stage = "flowering",
		pest_species = rep(c("stem borer", "Spodoptera frugiperda", "termites", NA_character_), each = nrow(r3)),
		pest_severity = as.character(c(
			r3$Monitoring_flowering_stage_rateStemborer_E5,
			r3$Monitoring_flowering_stage_rateFallarmyworm_E5,
			r3$Monitoring_flowering_stage_rateMite_E5,
			r3$Monitoring_flowering_stage_rateOtherPests_E5
		))
	)
	d3_pests <- d3_pests[!is.na(d3_pests$pest_severity), ]

	crop_cols <- c("pastcrop_Sorghum_E1", "pascrop_Maize_E1", "pascrop_Soybean_E1", "pascrop_Cowpea_E1",
		"pascrop_Groundnut_E1", "Event_1_Pepper_E1", "pascrop_Onion_E1", "pascrop_Okro_E1", "pascrop_Cassava_E1", "pascrop_Yam_E1")
	crops <- apply(r4[, crop_cols], 1, function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- x[!is.na(x) & x != ""]
		if (length(x) == 0) return(NA_character_)
		paste(x, collapse = ";")
	})

	d4 <- data.frame(
		country = r4$country,
		field_id = r4$Field_ID,
		plot_id = r4$Plot_ID,
		hhid = r4$HHID,
		treatment = r4$Trt,
		variety_type = r4$Variety,
		farmland = r4$Farm_Size_ha_E1,
		previous_crop = crops,
		crop_rotation = ifelse(r4$Crop_system_E1 == "Rotation (cereal-legume)", crops, NA_character_),
		previous_crop_residue_management = tolower(r4$Crop_Residue_MGT_E1),
		soil_drainage = c(Good = "well drained", Moderate = "moderately well drained")[r4$Field_Drainage_E1]
	)

	keys <- c("country", "field_id", "plot_id", "hhid", "treatment", "variety_type")
	d <- merge(d1, d2, by = keys, all.x = TRUE)
	d <- merge(d, d3, by = keys, all.x = TRUE)
	d <- merge(d, d4, by = keys, all.x = TRUE)

	d$record_id <- seq_len(nrow(d))
	dlong <- merge(d[, c(keys, "record_id")], d3_pests, by = keys)
	dlong <- dlong[, c("record_id", "date", "growth_stage", "pest_species", "pest_severity")]

	# zero-input nutrient levels known from omission treatments; applied rates unreported
	d$N_fertilizer <- ifelse(d$treatment %in% c("Control", "PK"), 0, NA_real_)
	d$P_fertilizer <- ifelse(d$treatment %in% c("Control", "NK"), 0, NA_real_)
	d$K_fertilizer <- ifelse(d$treatment %in% c("Control", "NP"), 0, NA_real_)

	d$trial_id <- d$field_id
	d$adm1 <- "Benue"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$crop <- "maize"
	d$geo_from_source <- TRUE
	d$yield_part <- "grain"
	d$country[d$country == "NG"] <- "Nigeria"
	d$variety_type[d$variety_type == "Hybrid"] <- "hybrid"

	soilmeta <- data.frame(variable = "soil_P", method = "Mehlich")

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}
