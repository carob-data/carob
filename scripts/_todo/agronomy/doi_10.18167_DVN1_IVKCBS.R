# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# grain_N_sd: standard deviation of grain_N, mg/g
# dmy_shoots: aboveground vegetative dry matter of rice at the observation date, kg/ha
# dmy_shoots_sd, crop_N_sd: standard deviations of dmy_shoots and crop_N, kg/ha
# soil_SWC_sd: standard deviation of soil_SWC, mm
# soil_NH4_stock, soil_NO3_stock: ammonium-N and nitrate-N in the soil layer or profile, kg/ha
# soil_N_min_sd, soil_NH4_stock_sd, soil_NO3_stock_sd: standard deviations of the mineral N stocks, kg/ha


carob_script <- function(path) {

"
Dataset for modelling agronomic and environmental performances of rainfed rice based cropping systems with or without legume in Magadascar

This dataset provide data for calibration and evaluation of the model Stics in the specific context of malagasy higlands with rice cultivar Nerica 4. Data include soil moisture and N initialization, fertilization applied (quality and quantity), cropping practices, data on rice biomass and grain, N in biomass and grain for two cropping seasons (2016/217 and 2017/2018) at Ivory station (19°33’18.90’’ lat. S, 46°24'53.83’’ long. E, 930 m a‧s‧l.).
"

issues <- "
	yield_moisture = 0 is inferred: yields are 0.84 to 0.88 of those of the same plots at 14% moisture in XYOHRP.
	Manure in 2017-2018 is 5 t/ha in the paper and one sheet (used), but 7.5 in another.
	Not stated if the residue amount is fresh or dry matter.
	The depth of the seasonal soil water and N measurements is not stated.
"

notes <- "
	Records are means of 4 blocks (8 plots for the rice monoculture).
	duplicate_of: the 4 records of the unfertilized treatments (F1) are means of plots that are in doi:10.18167/DVN1/XYOHRP (rotations RR and RVC).
	\"Standard error\" in the data is the standard deviation between plots (checked with the plot data in XYOHRP).
	Design, plot size, spacing, tillage and weeding are from Ripoche et al. 2021.
	Sowing took two days; the first is used.
	NPK 11-22-16 is N-P2O5-K2O; converted to elemental P and K.

	NOT PROCESSED: Fertilization: OM, C and DM content of the manure.
"

	uri <- "doi:10.18167/DVN1/IVKCBS"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIRAD; FOFIFA",
		publication = "doi:10.1016/j.agee.2021.107576",
		project = "STRADIV",
		design = "factorial randomized complete block; 4 blocks",
		data_type = "experiment",
		treatment_vars = "crop_rotation;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;grain_N;dmy_shoots;crop_N;soil_N_min_total;soil_SWC",
		related_to = "overlaps:doi_10.18167_DVN1_XYOHRP",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "DatasetModellingRiceLegume.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Rice Biomass & Grains")
	r2 <- carobiner::read.excel(f, sheet="Rice N Biomass & N Grains")
	r3 <- carobiner::read.excel(f, sheet="Fertilization", fix_names=TRUE)
	r4 <- carobiner::read.excel(f, sheet="DataResidues")
	r5 <- carobiner::read.excel(f, sheet="Soil Water and N content")
	r6 <- carobiner::read.excel(f, sheet="Moisture initialization")
	r7 <- carobiner::read.excel(f, sheet="Soil N initialization")
	names(r5) <- gsub(" +", " ", names(r5))

	## d1, d2: rice biomass and N uptake
	d1 <- data.frame(
		trial_id = r1$Year,
		treatment = paste(r1$Treatment, r1$Fertilization),
		date = as.character(as.Date(r1$`Date of Observation`)),
		type = r1$`Type of biomass`,
		dm = r1$`Mean amount (t/ha)` * 1000,
		dm_sd = r1$`Standard error` * 1000
	)
	d2 <- data.frame(
		trial_id = r2$Year,
		treatment = paste(r2$Treatment, r2$Fertilization),
		date = as.character(as.Date(r2$`Date of observation`)),
		type = r2$`Type of biomass`,
		N = r2$`Mean amount (kg/ha)`,
		N_sd = r2$`Standard error`
	)
	d1 <- merge(d1, d2, by=c("trial_id", "treatment", "date", "type"), all=TRUE)

	grain <- d1[d1$type == "Grain", ]
	d <- data.frame(
		trial_id = grain$trial_id,
		treatment = grain$treatment,
		rotation = sub(" .*", "", grain$treatment),
		fertilization = sub(".* ", "", grain$treatment),
		harvest_date = grain$date,
		yield = grain$dm,
		uncertainty = grain$dm_sd,
		uncertainty_type = "SD",
		grain_N = 1000 * grain$N / grain$dm,         # uptake to concentration
		grain_N_sd = 1000 * grain$N_sd / grain$dm
	)

	## d3: manure, elements are % of the dry matter
	manure <- r3[[grep("fumier", names(r3))]] * 1000
	d3 <- data.frame(
		trial_id = r3$Year,
		fertilization = r3$Fertilization,
		OM_amount = manure,
		N_organic = manure * r3[[grep("^N", names(r3))]] / 100,
		P_organic = manure * r3[[grep("^P", names(r3))]] / 100,
		K_organic = manure * r3[[grep("^K", names(r3))]] / 100,
		Ca_organic = manure * r3[[grep("^Ca", names(r3))]] / 100,
		Mg_organic = manure * r3[[grep("^Mg", names(r3))]] / 100
	)
	d <- merge(d, d3, by=c("trial_id", "fertilization"), all.x=TRUE)

	## d4: residue of the previous crop
	d4 <- data.frame(
		trial_id = c("1617"="2016-2017", "1718"="2017-2018")[as.character(r4$Year)],
		fertilization = r4$Fertilization,
		rotation = c("Mucuna-Crotalaria"="RMC", "Rice"="RR")[r4$`Type of residues`],
		residue_prevcrop = r4$`Amount before sowing (t/ha)` * 1000,
		residue_N = r4$`%Nsec` * 10,
		residue_C = r4$`%Csec` * 10
	)
	d <- merge(d, d4, by=c("trial_id", "fertilization", "rotation"), all.x=TRUE)
	d <- d[order(d$trial_id, d$treatment), ]

	## dates from the sheet "Cropping practices"
	first <- d$trial_id == "2016-2017"
	d$land_prep_date <- ifelse(first, "2016-11-02", "2017-10-09")
	d$planting_date <- ifelse(first, "2016-11-23", "2017-11-24")
	d$OM_date <- d$planting_date
	fert <- d$fertilization == "F2"
	d$fertilizer_date <- ifelse(first, "2016-11-23;2017-01-09;2017-02-06", "2017-11-24;2017-12-26;2018-01-31")
	d$fertilizer_date[!fert] <- NA

	# F2: 400 kg/ha of NPK 11-22-16 and 200 kg/ha of urea
	d$fertilizer_used <- fert
	d$fertilizer_type <- ifelse(fert, "NPK;urea", "none")
	d$fertilizer_amount <- ifelse(fert, 600, 0)
	d$N_fertilizer <- ifelse(fert, 400 * 0.11 + 200 * 0.46, 0)
	d$P_fertilizer <- ifelse(fert, 400 * 0.22 / 2.29, 0)
	d$K_fertilizer <- ifelse(fert, 400 * 0.16 / 1.2051, 0)
	d$N_splits <- ifelse(fert, 3L, 0L)
	d$OM_used <- TRUE
	d$OM_type <- "farmyard manure"

	d$crop <- "rice"
	d$variety <- "NERICA 4"
	d$crop_rotation <- ifelse(d$rotation == "RMC", "rice;velvet bean;crotalaria", "rice")
	d$previous_crop <- ifelse(d$rotation == "RMC", "velvet bean;crotalaria", "rice")
	d$residue_prevcrop_used <- TRUE
	d$yield_part <- "grain"
	d$yield_moisture <- 0

	# from Ripoche et al. 2021
	d$plot_area <- 45.9
	d$row_spacing <- 30
	d$plant_spacing <- 20
	d$land_prep_method <- "hoeing"        # by hand, to 15 cm
	d$tillage_depth <- 15
	d$weeding_done <- TRUE
	d$weeding_method <- "manual"
	d$soil_type <- "Ferralsol"

	d$country <- "Madagascar"
	d$adm1 <- "Vakinankaratra"
	d$adm2 <- "Mandoto"
	d$location <- "Ivory station"
	# 19°33'18.90" S, 46°24'53.83" E in the description
	d$latitude <- -(19 + 33/60 + 18.90/3600)
	d$longitude <- 46 + 24/60 + 53.83/3600
	d$elevation <- 930
	d$geo_from_source <- TRUE
	d$irrigated <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- seq_len(nrow(d))
	d$rotation <- d$fertilization <- NULL

	## long table: crop over time
	shoots <- d1[d1$type == "Vegetative biomass", ]
	d5 <- data.frame(
		trial_id = shoots$trial_id,
		treatment = shoots$treatment,
		date = shoots$date,
		dmy_shoots = shoots$dm,
		dmy_shoots_sd = shoots$dm_sd,
		crop_N = shoots$N,
		crop_N_sd = shoots$N_sd
	)

	# soil over time
	d6 <- data.frame(
		trial_id = r5$Year,
		treatment = paste(r5$Treatment, r5$Fertilization),
		date = as.character(as.Date(r5$`Date of observation`)),
		soil_SWC = r5$`Mean Soil water content (mm)`,
		soil_SWC_sd = r5$`Standard Error Soil water content`,
		soil_N_min_total = r5$`Mean Soil N (kgN/ha)`,
		soil_N_min_sd = r5$`Standard Error Soil N`,
		soil_NH4_stock = r5$`Mean Soil NH4 (kgN/ha)`,
		soil_NH4_stock_sd = r5$`Standard Error Soil NH4`,
		soil_NO3_stock = r5$`Mean Soil NO3 (kgN/ha)`,
		soil_NO3_stock_sd = r5$`Standard Error Soil NO3`
	)

	# soil profile before sowing
	d7 <- data.frame(
		trial_id = r6$Year,
		treatment = paste(r6$Treatment, r6$Fertilization),
		depth_top = as.numeric(sub("[-_].*", "", r6$Depth)),
		depth_bottom = as.numeric(sub(".*[-_]", "", r6$Depth)),
		soil_GWC = r6$`Relative moisture (%)` / 100
	)
	d8 <- data.frame(
		trial_id = r7$Year,
		treatment = paste(r7$Treatment, r7$Fertilization),
		depth_top = as.numeric(sub("[-_].*", "", r7$Depth)),
		depth_bottom = as.numeric(sub(".*[-_]", "", r7$Depth)),
		soil_NO3_stock = r7$`NO3 kg/ha`,
		soil_NH4_stock = r7$`NH4 kg/ha`
	)
	d8$soil_N_min_total <- d8$soil_NO3_stock + d8$soil_NH4_stock
	d7 <- merge(d7, d8, by=c("trial_id", "treatment", "depth_top", "depth_bottom"), all=TRUE)
	d7$growth_stage <- "before sowing"

	long <- carobiner::bindr(d5, d6, d7)
	long <- merge(d[, c("record_id", "trial_id", "treatment")], long, by=c("trial_id", "treatment"), all.y=TRUE)
	long$treatment <- NULL

	# the means of the yields in XYOHRP, multiplied with 0.84 to 0.88 (dry matter)
	d$duplicate_of <- ifelse(grepl("F1$", d$treatment), "doi_10.18167_DVN1_XYOHRP", NA)
	# keep these records when compiling, because the experiment is not complete without them
	d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
