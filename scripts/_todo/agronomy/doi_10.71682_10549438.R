# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# lodging: lodged plants (%)

## NEW VALUES
# OM_type: "supermagro" (liquid biofertilizer, fermented manure with minerals, sprayed on the leaves)


carob_script <- function(path) {

"
Results of a 7-Year Conservation Agriculture Experiment at the San Miguel Tlacamama Research Platform, Oaxaca, Mexico (2017–2023)

Rainfed maize production in southern Mexico is constrained by climate variability and soil fertility limitations. This dataset contains seven years of data from a long-term field experiment conducted at the San Miguel Tlacamama Research Platform, Oaxaca, Mexico, evaluating the effects of crop diversification (maize monoculture vs. maize–cowpea intercropping), stubble management (remove vs. keep), and fertilization (organic vs. organic–mineral fertilization). The database includes agronomic management data (tillage, residue management, planting density, plant spacing, and fertilization), crop yield data (maize and cowpea grain yield, sowing, emergence, flowering, maturity, harvest, plant height, and lodging), soil fertility data, maize grain nutritional quality data, and economic data (production costs, gross margin, and net profit).
"

issues <- "
	The data sheet has 51-12-15 NPK for all plots; the legend and operations sheets show that OF plots got none.
	The maize plant counts of 2018 and 2019 are the same for all 24 plots; one of the two must be a copy.
	The maize heights of 2020 and 2022 are the same for all 24 plots; one of the two must be a copy.
	The seed weights of 2021, 2022 and 2023 are the same for all plots (maize and cowpea).
	Of the 12 cowpea seed weights of 2017 and 2018, 9 are the same.
	Maize plant density in 2017 and 2018 (up to 8.7 per m2) is higher than the sowing density (6 per m2).
	The year of the grain quality samples (12 plots) is not reported.
	The sampling depth, units and methods of the soil data are not reported.
"

notes <- "
	There is one record per crop; plots with maize and cowpea have two records per year.
	12-15 (P-K) is taken to be P2O5 and K2O, as is usual in Mexico; the legend has 'kg of P' and 'kg of K'.
	NPK was given in three splits (17-12-15, 17-0-0, 17-0-0); dates are from the yearly operations sheets.
	OF is Supermagro only: three sprays (four in 2023) of 5 l/ha (2017-2018) or about 10 l/ha (2019-2023).
	yield_moisture is from Yield_dry / Yield_moist; for cowpea in 2018 that is 14%, not 12% as reported.
	Heights for 2020 and 2022 are in m; '3.09.8' is 309.8 cm. Lodging is a fraction for 2017, 2018 and 2021.
	Costs, crop value and benefits are for the whole plot (both crops) and are only given with maize.
	The soil samples have no date. Their 'Maize Yield' is the mean of 2017-2023, so they are with the 2023 maize records.
	soil_FC and soil_PWP are in %; soil_SP is the saturation point.
	In 2021 there were only two replicates.
	The moisture content at harvest ('Moist') has impossible values (-0.11 to 0.66) and was left out.
	NOT PROCESSED: grain quality data (no year).
	NOT PROCESSED: weeding, pest control and labour costs in the operations sheets.
"

	uri <- "doi:10.71682/10549438"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; UACH",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "intercrops;residue_prevcrop_used;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "DAT-SMTlacamamaExperiments.xlsx"]
	r <- carobiner::read.excel(f, sheet="San Miguel Tlacamama_OAX", na=c("", "NA", "N/A"))
	rs <- carobiner::read.excel(f, sheet="Soil data", fix_names=TRUE)

	d <- data.frame(
		record_id = 1:nrow(r),
		year = r$Year,
		plot_id = as.character(r$Parcela),
		trt = r$Num_Trat,
		rep = as.integer(r$Num_Rep),
		treatment = r$Name_tr,
		crop = ifelse(r$Crop == "Bean", "cowpea", "maize"),
		intercropped = r$Intercropping == "Maize-Cowpea",
		variety = ifelse(r$Crop == "Bean", NA, "Tuxpeño Amarillo"),
		residue_prevcrop_used = r$Residue == "Kept",
		previous_crop_residue_perc = r$Res_perc,
		planting_date = as.character(as.Date(r$Sowing_date)),
		emergence_date = as.character(as.Date(r$Emergence_date)),
		flowering_date = as.character(as.Date(r$Flower_days)),
		maturity_date = as.character(as.Date(r$Mat_days)),
		harvest_date = as.character(as.Date(r$Harvest_date)),
		seed_density = r$Seed_dens,
		# m to cm
		row_spacing = r$Row_dist * 100,
		plant_spacing = r$Intrarow * 100,
		# per m2 to per ha
		plant_density = as.numeric(r$Plants_m2) * 10000,
		plant_height = as.numeric(gsub("3.09.8", "309.8", r$Height, fixed=TRUE)),
		lodging = as.numeric(r$Lodging),
		seed_weight = r$Thousand,
		yield = r$Yield_moist,
		yield_dry = r$Yield_dry,
		yield_moisture = round(100 * (1 - r$Yield_dry / r$Yield_moist)),
		variable_cost = as.numeric(r$Cost),
		crop_value = as.numeric(r$Gross),
		net_benefit = as.numeric(r$Profit)
	)

	# m to cm
	i <- d$year %in% c(2020, 2022)
	d$plant_height[i] <- d$plant_height[i] * 100
	# fraction to %
	i <- d$year %in% c(2017, 2018, 2021)
	d$lodging[i] <- d$lodging[i] * 100

	d$currency <- ifelse(is.na(d$variable_cost), NA, "MXN")
	d$intercrops <- ifelse(d$crop == "maize", "cowpea", "maize")
	d$intercrops[!d$intercropped] <- "none"
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")

	# NPK 51-12-15 (N-P2O5-K2O) for the "OMF" treatments
	d$fertilizer_used <- grepl("OMF", d$treatment)
	d$fertilizer_type <- ifelse(d$fertilizer_used, "NPK;unknown", "none")
	d$N_fertilizer <- ifelse(d$fertilizer_used, 51, 0)
	d$P_fertilizer <- ifelse(d$fertilizer_used, 12 / 2.29, 0)
	d$K_fertilizer <- ifelse(d$fertilizer_used, 15 / 1.2051, 0)
	d$N_splits <- ifelse(d$fertilizer_used, 3L, 0L)
	d$OM_used <- TRUE
	d$OM_type <- "supermagro"

	# from the yearly operations sheets; the herbicides before sowing and, only for maize without cowpea, after sowing
	ops <- data.frame(
		year = 2017:2023,
		fertilizer_date = c("2017-07-06;2017-07-18;2017-08-06", "2018-08-14;2018-08-25;2018-09-24", "2019-07-18;2019-08-08;2019-09-04", "2020-07-28;2020-08-06;2020-09-08", "2021-07-13;2021-07-23;2021-08-25", "2022-07-20;2022-08-02;2022-08-31", "2023-07-25;2023-08-03;2023-08-29"),
		herbicide_product = c("glyphosate;2,4-D", "glyphosate;2,4-D", "glyphosate;2,4-D", "glyphosate;2,4-D", "glyphosate", "glyphosate", "glyphosate"),
		glufosinate = c(FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE),
		seed_maize = 20,
		seed_cowpea = c(5, 8, 8, 8, 6, 6, 6)
	)
	d <- merge(d, ops, by="year")
	d$fertilizer_date[!d$fertilizer_used] <- NA
	i <- d$glufosinate & !d$intercropped
	d$herbicide_product[i] <- paste0(d$herbicide_product[i], ";glufosinate-ammonium")
	d$herbicide_used <- TRUE
	d$insecticide_used <- TRUE
	d$weeding_done <- TRUE
	d$seed_rate <- ifelse(d$crop == "maize", d$seed_maize, d$seed_cowpea)
	d$glufosinate <- d$seed_maize <- d$seed_cowpea <- NULL

	soil <- data.frame(
		year = 2023,
		crop = "maize",
		trt = rs$Num_Trat,
		rep = as.integer(rs$Num_Rep),
		soil_SP = rs$SP,
		soil_FC = rs$FC,
		soil_PWP = rs$PWP,
		soil_Ksat = rs$HC,
		soil_bd = rs$BD,
		soil_SOM = rs$SOM,
		soil_P = rs$P,
		soil_K = rs$K,
		soil_Ca = rs$Ca,
		soil_Mg = rs$Mg,
		soil_Al = rs$Al,
		soil_S = rs$S,
		soil_NO3 = rs$NO3,
		soil_pH = rs$pH,
		soil_CEC = rs$CEC,
		soil_Na = rs$Na,
		soil_Fe = rs$Fe,
		soil_Zn = rs$Zn,
		soil_Mn = rs$Mn,
		soil_Cu = rs$Cu
	)
	d <- merge(d, soil, by=c("year", "crop", "trt", "rep"), all.x=TRUE)
	d <- d[order(d$record_id), ]

	d$trial_id <- paste("San Miguel Tlacamama", d$year)
	d$year <- d$trt <- NULL

	d$country <- "Mexico"
	d$adm1 <- "Oaxaca"
	d$location <- "San Miguel Tlacamama"
	d$LTE_name <- "San Miguel Tlacamama Research Platform"
	# 98°05'45.5" W, 16°26'47" N
	d$longitude <- -(98 + 5/60 + 45.5/3600)
	d$latitude <- 16 + 26/60 + 47/3600
	d$geo_from_source <- TRUE
	d$elevation <- 265
	d$soil_type <- "Regosol"
	d$plot_area <- 48
	d$land_prep_method <- "none"
	d$irrigated <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
