# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Crop yield, soil carbon stocks and fractions in a 20-year experiment with fertilizer and compost addition in Ivory Coast

These are the raw data of the paper 'Sustaining maize yields and soil carbon following land clearing in the forest–savannah transition zone of West Africa: Results from a 20-year experiment' authored by Rémi Cardinael, Hervé Guibert, Soumaïla T. Kouassi Brédoumy, Jacques Gigou, Kouadio Emmanuel N'Goran, Marc Corbeels. 

More specificially, the dataset contains weather data, crop yield, soil properties including soil organic carbon stocks and fractions from a long-term experiment (1971-1992) in Ivory Coast combining 12 treatments, replicated 8 times, of different combinations of mineral nitrogen fertilizer and compost additions.
"

issues <- "
	The moisture content of the grain is not reported. It is probably 15% for maize, because the dry matter yields of this trial in doi:10.18167/DVN1/EGJXVL are 0.85 times the yields here.
	The moisture content of cowpea, groundnut and soybean yield is unknown.
	Fractionation sheet does not include plot_id/date keys for direct linking to the main plot table.
	Monthly max/min air temperature sheets are annual/monthly summaries rather than daily series and are not merged into wth.
"

notes <- "
	Added soil_SOC (Corg_mg_g / 10 -> %) and soil_exch_bases (Sum_bases_ech_cmole_kg) from the Soil sheet.
	Converted residue_C from Straw_tC / Straw_DM * 1000 (mg/g, ~430 mg/g) where Straw_DM >= 0.05 t/ha (excluding 2-decimal rounding artifacts on 0.01 t/ha cowpea straw).
	Removed suppressWarnings() by passing na = 'NA' when reading Yield sheet; omitted unreported P_fertilizer, K_fertilizer, and irrigated.
	duplicate_in: the treatment means of 672 plots (N rates of 0 and 160, 1971-1983) are also in doi:10.18167/DVN1/EGJXVL.
"

	uri <- "doi:10.18167/DVN1/MHLKKW"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; UNA; CNRA",
		publication = "doi:10.1016/j.fcr.2021.108335",
		project = NA,
		design = "randomized block design",
		data_type = "experiment",
		treatment_vars = "OM_used;fertilizer_used",
		response_vars = "yield;soil_SOC",
		related_to = "overlaps:doi_10.18167_DVN1_EGJXVL",
		carob_contributor = "Illiana Kwenda",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-07-24",
		carob_completion = 80,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "Dataset_Gagnoa.xlsx"]

	r1b <- carobiner::read.excel(f1, sheet = "Yield", na = "NA")
	r1c <- carobiner::read.excel(f1, sheet = "Soil", na = "NA")
	r1e <- carobiner::read.excel(f1, sheet = "Rainfall")

	d1 <- data.frame(
		country = "Côte d'Ivoire",
		location = "Institut des Savanes (IDESSA), Gagnoa research station",
		plot_id = as.character(r1b$ID),
		date = as.character(r1b$Date),
		treatment = as.character(r1b$Treatment),
		variety = r1b$Variety,
		rep = as.integer(r1b$Replicate),
		OM_amount = r1b$Compost_tDM * 1000, # tDM/ha -> kg/ha
		N_fertilizer = r1b$Treat_Fertilizer_kgN,
		yield = r1b$Grain_yield * 1000,
		soil_C_litter = r1b$ABG_tC * 1000,
		dmy_roots = r1b$Root_DM * 1000, # tDM/ha -> kg/ha
		dmy_residue = r1b$Straw_DM * 1000, # tDM/ha -> kg/ha
		# Straw_tC (t C/ha) / Straw_DM (t DM/ha) * 1000 -> mg/g (skip Straw_DM < 0.05 rounding artifacts)
		residue_C = ifelse(!is.na(r1b$Straw_DM) & r1b$Straw_DM >= 0.05, 1000 * r1b$Straw_tC / r1b$Straw_DM, NA_real_),
		crop = tolower(r1b$Crop),
		cycle = r1b$Cycle
	)

	## Crop = second == "Bare fallow" # from paper
	d1$crop[d1$crop == "fallow" | d1$crop == "second"] <- "none"
	d1$OM_used <- r1b$Treat_Compost_tDM > 0
	d1$OM_type <- ifelse(d1$OM_used, "compost", "none")
	d1$fertilizer_used <- r1b$Treat_Fertilizer_kgN > 0

	d2 <- data.frame(
		plot_id = as.character(r1c$ID),
		date = as.character(r1c$Date),
		treatment = as.character(r1c$Traitement),
		rep = as.integer(ifelse(r1c$Replicate == "Composite", NA, r1c$Replicate)),
		soil_SOC = as.numeric(r1c$Corg_mg_g) / 10, # mg/g -> %
		soil_pH = as.numeric(r1c$pH_water),
		soil_pH_KCl = as.numeric(r1c$pH_KCl),
		soil_K_exch = as.numeric(r1c$K_ech_cmole_kg),
		soil_Ca_exch = as.numeric(r1c$Ca_ech_cmole_kg),
		soil_Na_exch = as.numeric(r1c$Na_ech_cmole_kg),
		soil_Mg_exch = as.numeric(r1c$Mg_ech_cmole_kg),
		soil_exch_bases = as.numeric(r1c$Sum_bases_ech_cmole_kg),
		soil_P = as.numeric(r1c$P_ass_mg_kg),
		soil_P_total = as.numeric(r1c$P_tot_mg_kg),
		soil_N_total = as.numeric(r1c$Ntot_mg_g) * 1000, # mg/g -> mg/kg
		soil_CEC = as.numeric(r1c$CEC_cmole_kg)
	)
	d2$soil_pH_KCl[d2$soil_pH_KCl == 1.09] <- NA

	d <- merge(d1, d2, by = c("plot_id", "date", "rep", "treatment"), all.x = TRUE, sort = FALSE)

	d$trial_id <- paste(d$date, d$cycle, sep = "_")
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	# article has 06°08' N, 5°56' W (6.133, -5.9333); geo_uncertainty set to 500 m
	d$longitude <- -5.9333
	d$latitude <- 6.133
	d$geo_uncertainty <- 500
	d$geo_from_source <- TRUE

	# weather data
	wth <- data.frame(
		date = as.character(r1e$Date),
		prec = r1e$Rain,
		country = "Côte d'Ivoire",
		location = "Institut des Savanes (IDESSA), Gagnoa research station",
		longitude = -5.9333,
		latitude = 6.133,
		geo_uncertainty = 500,
		geo_from_source = TRUE
	)

	### from paper
	d$planting_date <- ifelse(d$cycle == "First", paste0(d$date, "-04"), paste0(d$date, "-08"))
	d$harvest_date <- ifelse(d$cycle == "First", paste0(d$date, "-08"), paste0(as.numeric(d$date) + 1, "-01"))
	d$cycle <- NULL

	# the treatment means of these plots are in EGJXVL: 0 and 160 kg N/ha, with and without compost, 1971 to 1983
	# found by comparing the mean yields; they are multiplied with 0.85 (maize) or 0.875 (soybean) in that dataset
	d$duplicate_in <- ifelse(d$treatment %in% c(1, 5, 7, 11) & d$date <= 1983 & d$crop != "none", "doi_10.18167_DVN1_EGJXVL", NA)

	d$yield_part <- "grain"
	# not reported; derived from the dry matter yields in doi:10.18167/DVN1/EGJXVL
	d$yield_isfresh <- TRUE
	d$yield_moisture <- ifelse(d$crop == "maize", 15, NA)

	carobiner::write_files(path, meta, d, wth = wth, issues=issues, notes=notes)
}

