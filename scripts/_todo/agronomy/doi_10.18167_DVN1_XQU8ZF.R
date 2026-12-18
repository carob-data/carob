# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# fertilization_level: categorical fertilization treatment code (HF = normal fertilization, LF = 50% reduced fertilization)
# irrigation_level: fractional irrigation treatment level (0.25, 0.5, 0.75, 1; dimensionless)
# boll_density: number of bolls per hectare (bolls/ha; converted from bolls/m2)
# boll_weight: mean boll weight (g/boll)
# boll_harvest_index: seedcotton weight divided by total boll weight (%)
# fiber_percentage: fiber (lint) content of seedcotton, ginning outturn (%)
# fiber_moisture: HVI fiber moisture (%)
# fiber_micronaire: HVI fiber micronaire
# fiber_maturity: HVI fiber maturity ratio (0-1)
# fiber_length: HVI upper-half mean fiber length (mm)
# fiber_uniformity: HVI fiber length uniformity (%)
# fiber_short: HVI short fiber (%)
# fiber_strength: HVI fiber strength (g/tex)
# fiber_elongation: HVI fiber elongation (%)
# fiber_reflectance: HVI fiber reflectance Rd (%)
# fiber_yellowness: HVI fiber yellowness +b (Hunter yellowness index)
# node_number: main-stem node count (nodes/plant; in long table)

## NEW VALUES
# yield_part: seedcotton (un-ginned seed cotton)

carob_script <- function(path) {

"
Cotton experimental dataset for modeling cultivar * irrigation * fertilization interactions in Greece from 2018 to 2020

Cotton dataset collected on HAO-DEMETER research station in Thessaloniki, Greece from 2018 to 2020. The experiment was set up to study 3 agronomic factors: 4 cultivars, 4 levels of irrigation, 2 levels of fertilization.
The dataset includes cotton phenology, morphology, physiology, leaf area index, biomass, yield components and fiber quality.
"

	issues <- "
	2019 plot 25 (Assos, HF, 0.5) has biomass_leaf_70 = 0 despite LAI = 2.95 and height = 70.6 cm; kept as reported.
"

	notes <- "
	Associated publication (found by search): Tsaliki et al. (2024), Sustainability 16(1):347 (doi:10.3390/su16010347, TomorrowS project).
	Paper supplies coordinates, split-split-plot design, plot size, 0-30 cm soil (Table 1), fertilizers (Table 2), irrigation (400 mm at 100%), pesticides, wheat previous crop, and harvest dates.
	Biomass (g per 5 plants) converted to kg/ha using 12.5 plants/m2; Metadata sheet swapped reproductive_70/120 labels (column names used).
	Replicate derived from plot numbering (six 16-plot blocks/year); moisture is HVI fiber moisture and length_uniformity is %.
	Seedcotton yield reaches 8730 kg/ha (legitimate, 7.0 g/boll x 124.7 bolls/m2); 2020 plot 66 lacks anthesis date/DAP.
	MISSING
	yield_moisture; S_fertilizer (Table 2 lists 0-0-30 potassium sulphate without S/Mg content).
"

	uri <- "doi:10.18167/DVN1/XQU8ZF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "DIMITRA;CIRAD",
		publication = "doi:10.3390/su16010347",
		project = "TomorrowS",
		design = "split-split-plot",
		data_type = "experiment",
		treatment_vars = "variety;N_fertilizer;P_fertilizer;K_fertilizer;irrigation_amount",
		response_vars = "yield;anthesis_days;LAI;SPAD;plant_height;dmy_leaves;dmy_stems;dmy_storage",
		carob_LLM = "Gemini 4 Neon",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 100,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Cotton dataset Greece 2018 to 2020"]
	r <- carobiner::read.excel(f, sheet="Dataset", na="NA")

	# Fertilizer product rates (kg/ha) from Tsaliki et al. (2024) Table 2 (doi:10.3390/su16010347):
	# Basal (before planting): MAP (12-52-0), DAS (21-0-0), SOP (0-0-30).
	# Top-dressing (at squaring stage): granular AN (33.5-0-0).
	# HF (normal): 2018 & 2020 = 200 MAP, 300 DAS, 350 SOP, 120 AN; 2019 = 200 MAP, 200 DAS, 0 SOP, 250 AN.
	# LF (low): 50% of HF in all years.
	ffac <- ifelse(r$ferti == "HF", 1, 0.5)
	map_rate <- 200 * ffac
	das_rate <- ifelse(r$year == 2019, 200, 300) * ffac
	sop_rate <- ifelse(r$year == 2019, 0, 350) * ffac
	an_rate <- ifelse(r$year == 2019, 250, 120) * ffac

	yr_idx <- match(r$year, c(2018, 2019, 2020))

	d <- data.frame(
		trial_id = as.character(as.integer(r$year)),
		record_id = as.integer(seq_len(nrow(r))),
		plot_id = as.character(as.integer(r$plot)),
		# Six 16-plot blocks per year: plots 1-48 HF (reps 1-3), plots 49-96 LF (reps 1-3)
		rep = as.integer(((r$plot - 1) %% 48) %/% 16 + 1),
		country = "Greece",
		adm1 = "Macedonia and Thrace",
		adm2 = "Central Macedonia",
		adm3 = "Thermi",
		location = "Thermi",
		site = "Institute of Plant Breeding and Genetic Resources",
		# Coordinates from Tsaliki et al. (2024): 40°32'08.75" N, 23°00'21.47" E
		latitude = 40.53576,
		longitude = 23.00596,
		geo_from_source = TRUE,
		crop = "cotton",
		previous_crop = "wheat",
		variety = r$cultivar,
		treatment = paste(r$cultivar, r$ferti, r$irrig),
		fertilization_level = r$ferti,
		irrigation_level = as.numeric(r$irrig),
		planting_date = as.character(as.Date(r$planting_date, tz="UTC")),
		# Harvest dates from Tsaliki et al. (2024): 3 Oct 2018, 30 Sep 2019, 27 Sep 2020
		harvest_date = c("2018-10-03", "2019-09-30", "2020-09-27")[yr_idx],
		flowering_date = as.character(as.Date(r$anthesis_date, tz="UTC")),
		anthesis_days = as.numeric(r$anthesis_DAP),
		# Plot geometry from Tsaliki et al. (2024): 6 rows x 0.80 m spacing x 10 m length
		row_spacing = 80,
		plot_length = 10,
		plot_width = 4.8,
		plot_area = 48,
		plant_density = as.numeric(r$plant_density_m2) * 10000,
		fertilizer_used = TRUE,
		fertilizer_type = ifelse(r$year == 2019, "MAP;DAS;AN", "MAP;DAS;SOP;AN"),
		N_splits = 2L,
		N_fertilizer = round(map_rate * 0.12 + das_rate * 0.21 + an_rate * 0.335, 2),
		P_fertilizer = round(map_rate * 0.52 / 2.29, 2),
		K_fertilizer = round(sop_rate * 0.30 / 1.2051, 2),
		irrigated = TRUE,
		# 12 mm establishment sprinkler irrigation + 5 drip irrigations during flowering; 4000 m3/ha (400 mm) at 100%
		irrigation_method = "drip",
		irrigation_number = 6L,
		irrigation_amount = as.numeric(r$irrig) * 400,
		# Herbicides from Tsaliki et al. (2024): pendimethalin at planting, fluazifop-P-butyl at 30 DAP; no insecticides
		herbicide_used = TRUE,
		herbicide_product = "pendimethalin;fluazifop-p-butyl",
		herbicide_times = 2L,
		herbicide_timing = "0, 30",
		insecticide_used = FALSE,
		# Soil properties (0-30 cm) from Tsaliki et al. (2024) Table 1
		depth_top = 0,
		depth_bottom = 30,
		soil_texture = "silty loam",
		soil_sand = c(47.2, 48.0, 44.0)[yr_idx],
		soil_silt = c(33.6, 36.0, 38.0)[yr_idx],
		soil_clay = c(19.2, 16.0, 18.0)[yr_idx],
		soil_pH = c(7.7, 7.8, 7.6)[yr_idx],
		soil_SOM = c(0.40, 1.60, 0.58)[yr_idx],
		soil_EC = c(0.28, 0.56, 0.56)[yr_idx],
		# Reported as NO3-N (mg/kg) in Table 1
		soil_NO3 = c(4.2, 13.5, 12.2)[yr_idx],
		soil_P = c(2.8, 13.4, 3.1)[yr_idx],
		soil_K = c(71, 607, 134)[yr_idx],
		yield = as.numeric(r$seedcotton_yield_kgha),
		yield_part = "seedcotton",
		boll_density = as.numeric(r$boll_nb_m2) * 10000,
		boll_weight = as.numeric(r$boll_weight_g),
		boll_harvest_index = as.numeric(r$boll_harvest_index),
		fiber_percentage = as.numeric(r$fiber_percentage),
		fiber_moisture = as.numeric(r$moisture),
		fiber_micronaire = as.numeric(r$micronaire),
		fiber_maturity = as.numeric(r$maturity),
		fiber_length = as.numeric(r$length),
		fiber_uniformity = as.numeric(r$length_uniformity),
		fiber_short = as.numeric(r$short_fiber),
		fiber_strength = as.numeric(r$strength),
		fiber_elongation = as.numeric(r$elongation),
		fiber_reflectance = as.numeric(r$reflectance),
		fiber_yellowness = as.numeric(r$b),
		on_farm = FALSE,
		is_survey = FALSE
	)

	# g per 5 plants to kg/ha using recorded plant density (12.5 plants/m2 -> * 25)
	per5_to_kgha <- as.numeric(r$plant_density_m2) / 5 * 10

	piece <- function(dap, lai, spad, height, nodes, leaf, stem, repro) {
		data.frame(
			record_id = d$record_id,
			DAP = as.integer(dap),
			LAI = as.numeric(lai),
			SPAD = as.numeric(spad),
			plant_height = as.numeric(height),
			node_number = as.numeric(nodes),
			dmy_leaves = as.numeric(leaf) * per5_to_kgha,
			dmy_stems = as.numeric(stem) * per5_to_kgha,
			# Reproductive dry biomass (squares, flowers, bolls)
			dmy_storage = as.numeric(repro) * per5_to_kgha
		)
	}

	long <- rbind(
		piece(70, r$lai_70, r$spad_70, r$height_70, r$node_nb_70, r$biomass_leaf_70, r$biomass_stem_70, r$biomass_reproductive_70),
		piece(80, r$lai_80, NA, NA, NA, NA, NA, NA),
		piece(100, r$lai_100, NA, NA, NA, NA, NA, NA),
		piece(110, NA, r$spad_110, NA, NA, NA, NA, NA),
		piece(120, r$lai_120, NA, r$height_120, r$node_nb_120, r$biomass_leaf_120, r$biomass_stem_120, r$biomass_reproductive_120)
	)
	meas_cols <- c("LAI", "SPAD", "plant_height", "node_number", "dmy_leaves", "dmy_stems", "dmy_storage")
	long <- long[rowSums(!is.na(long[, meas_cols])) > 0, ]
	rownames(long) <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
