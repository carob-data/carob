# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# boll_density: number of cotton bolls (bolls/ha)
# boll_weight: mean weight of the seed cotton of one boll (g)
# boll_harvest_index: seed cotton as percentage of the total weight of the boll (%)
# ginning_outturn: lint as percentage of the seed cotton (%)
# fiber_moisture: fiber moisture (%)
# fiber_micronaire: micronaire
# fiber_maturity: fiber maturity ratio (0-1)
# fiber_length: upper half mean length of the fiber (mm)
# fiber_uniformity: uniformity of the fiber length (%)
# fiber_short: percentage of short fibers (%)
# fiber_strength: fiber strength (g/tex)
# fiber_elongation: elongation of the fiber at breaking (%)
# fiber_reflectance: reflectance of the fiber (%)
# fiber_yellowness: yellowness (+b) of the fiber
# node_number: number of nodes on the main stem; in the long table


carob_script <- function(path) {

"
Cotton experimental dataset for modeling cultivar * irrigation * fertilization interactions in Greece from 2018 to 2020

Cotton dataset collected on HAO-DEMETER research station in Thessaloniki, Greece from 2018 to 2020. The experiment was set up to study 3 agronomic factors: 4 cultivars, 4 levels of irrigation, 2 levels of fertilization.
The dataset includes cotton phenology, morphology, physiology, leaf area index, biomass, yield components and fiber quality.
"

issues <- "
	The sulfur in the fertilizers is not included: the potassium sulfate was 0-0-30, with an unknown S content.
	The moisture content of the seed cotton is not reported.
	The irrigation amount of 100% (400 mm) is for all three years; amounts by year are not reported.
"

notes <- "
	Not in the data, but in the publication: fertilizers, irrigation, weed control, soil (0-30 cm), harvest dates and coordinates.
	HF is the normal fertilizer rate and LF is half of it; the treatment also has the fraction of full irrigation.
	The replicates are not in the data; they were derived from the plot numbers (three blocks of 16 plots for each fertilizer level).
	Biomass is converted from g per 5 plants with a density of 12.5 plants/m2; it varies a lot between plots.
	The metadata have the reproductive biomass at 70 and 120 days swapped; the column names were used.
	Leaf biomass at 70 days is zero for plot 25 in 2019 (Assos, LAI is 2.95), and was removed.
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
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Cotton dataset Greece 2018 to 2020"]
	r <- carobiner::read.excel(f, sheet="Dataset", na="NA")

	# Fertilizer product rates (kg/ha) from Tsaliki et al. (2024) Table 2 (doi:10.3390/su16010347):
	# Basal (before planting): MAP (12-52-0), DAS (21-0-0), SOP (0-0-30).
	# Top-dressing (at squaring stage): granular AN (33.5-0-0).
	# HF (normal): 2018 & 2020 = 200 MAP, 300 DAS, 350 SOP, 120 AN; 2019 = 200 MAP, 200 DAS, 0 SOP, 250 AN.
	# LF (low): 50% of HF in all years.
	fr <- ifelse(r$ferti == "HF", 1, 0.5)
	map_rate <- 200 * fr
	das_rate <- ifelse(r$year == 2019, 200, 300) * fr
	sop_rate <- ifelse(r$year == 2019, 0, 350) * fr
	an_rate <- ifelse(r$year == 2019, 250, 120) * fr

	yr_idx <- match(r$year, c(2018, 2019, 2020))

	d <- data.frame(
		trial_id = paste0("Thermi_", r$year),
		record_id = 1:nrow(r),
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
		geo_from_source = FALSE,
		geo_source = "doi:10.3390/su16010347",
		crop = "cotton",
		previous_crop = "wheat",
		variety = r$cultivar,
		treatment = paste(r$cultivar, r$ferti, r$irrig),
		planting_date = as.character(as.Date(r$planting_date)),
		# Harvest dates from Tsaliki et al. (2024): 3 Oct 2018, 30 Sep 2019, 27 Sep 2020
		harvest_date = c("2018-10-03", "2019-09-30", "2020-09-27")[yr_idx],
		flowering_date = as.character(as.Date(r$anthesis_date)),
		anthesis_days = r$anthesis_DAP,
		# Plot geometry from Tsaliki et al. (2024): 6 rows x 0.80 m spacing x 10 m length
		row_spacing = 80,
		plot_length = 10,
		plot_width = 4.8,
		plot_area = 48,
		plant_density = r$plant_density_m2 * 10000,
		fertilizer_used = TRUE,
		fertilizer_type = ifelse(r$year == 2019, "MAP;DAS;AN", "MAP;DAS;SOP;AN"),
		N_splits = 2L,
		N_fertilizer = map_rate * 0.12 + das_rate * 0.21 + an_rate * 0.335,
		P_fertilizer = map_rate * 0.52 / 2.29,
		K_fertilizer = sop_rate * 0.30 / 1.2051,
		irrigated = TRUE,
		# 12 mm establishment sprinkler irrigation + 5 drip irrigations during flowering; 4000 m3/ha (400 mm) at 100%
		irrigation_method = "sprinkler;drip",
		irrigation_number = 6L,
		irrigation_amount = r$irrig * 400,
		# Herbicides from Tsaliki et al. (2024): pendimethalin at planting, fluazifop-P-butyl at 30 DAP; no insecticides
		herbicide_used = TRUE,
		herbicide_product = "pendimethalin;fluazifop-p-butyl",
		herbicide_times = 2L,
		herbicide_timing = "0;30",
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
		yield = r$seedcotton_yield_kgha,
		yield_part = "bolls",
		yield_isfresh = TRUE,
		boll_density = r$boll_nb_m2 * 10000,
		boll_weight = r$boll_weight_g,
		boll_harvest_index = r$boll_harvest_index,
		ginning_outturn = r$fiber_percentage,
		fiber_moisture = r$moisture,
		fiber_micronaire = r$micronaire,
		fiber_maturity = r$maturity,
		fiber_length = r$length,
		fiber_uniformity = r$length_uniformity,
		fiber_short = r$short_fiber,
		fiber_strength = r$strength,
		fiber_elongation = r$elongation,
		fiber_reflectance = r$reflectance,
		fiber_yellowness = r$b,
		on_farm = FALSE,
		is_survey = FALSE
	)

	# g per 5 plants to kg/ha using recorded plant density (12.5 plants/m2 -> * 25)
	per5_to_kgha <- r$plant_density_m2 / 5 * 10

	r$biomass_leaf_70[r$biomass_leaf_70 == 0] <- NA

	n <- nrow(r)
	long <- data.frame(
		record_id = rep(d$record_id, 5),
		DAP = rep(c(70L, 80L, 100L, 110L, 120L), each=n),
		LAI = c(r$lai_70, r$lai_80, r$lai_100, rep(NA, n), r$lai_120),
		SPAD = c(r$spad_70, rep(NA, 2*n), r$spad_110, rep(NA, n)),
		plant_height = c(r$height_70, rep(NA, 3*n), r$height_120),
		node_number = c(r$node_nb_70, rep(NA, 3*n), r$node_nb_120),
		dmy_leaves = c(r$biomass_leaf_70 * per5_to_kgha, rep(NA, 3*n), r$biomass_leaf_120 * per5_to_kgha),
		dmy_stems = c(r$biomass_stem_70 * per5_to_kgha, rep(NA, 3*n), r$biomass_stem_120 * per5_to_kgha),
		# squares, flowers and bolls
		dmy_storage = c(r$biomass_reproductive_70 * per5_to_kgha, rep(NA, 3*n), r$biomass_reproductive_120 * per5_to_kgha)
	)
	# LAI was not measured in one of the years
	long <- long[!((long$DAP %in% c(80, 100)) & is.na(long$LAI)), ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
