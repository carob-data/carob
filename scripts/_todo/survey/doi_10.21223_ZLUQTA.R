# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# storage_weight_loss (numeric, %): loss of fresh weight of the tubers during storage (weighed with sprouts)

carob_script <- function(path) {

"
Dataset for: Development of LB-Resistant Potato Varieties Through Participatory Selection in Jumla, 2013

New LB-resistant potato varieties with improved yield, resistance, and nutritional traits identified and proposed for release through multistakeholder participatory selection (Participatory variety selection of varieties)
"

	issues <- "
	This is a variety trial, not a survey. It should be in the group varieties_potato.
	The coordinates in the source are 100 km from Jumla and are not used.
	The date of the harvest is not given; the evaluation at harvest (16 to 18 September) is used.
"

	notes <- "
	Mother trial (3 replicates) and four farmers' fields with one replicate (baby trials).
	Yields are not adjusted for missing plants (TTYNA and MTYNA in the source).
	Fertilizer is 100 kg N, 100 kg P2O5 and 60 kg K2O per ha; the amounts per plot show that these are oxides.
	Soil: mean of samples MS1 and MS2 for the mother trial; BS1 for baby trial 1; none for the other baby trials.
	CIP800048 is Desiree and CIP390478.9 is Tacna.
	Weather: 'Traces' of rain and empty cells are 0 mm (no zeros are recorded).
	NOT PROCESSED: votes of farmers, selection criteria, vigor and flowering scores, organoleptic tests.
	MISSING: late blight severity and fungicide use; names and exact locations of the baby trials.
"

	uri <- "doi:10.21223/ZLUQTA"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; LI-BIRD",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;storage_weight_loss",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f4 <- ff[basename(ff) == "04_data_yield_F4_ Harvest_Mother.xlsx"]
	f5 <- ff[basename(ff) == "05_data_yield_F5_harvest_Baby.xlsx"]
	f6 <- ff[basename(ff) == "06_data_F8_Dormancy.xlsx"]
	f9 <- ff[basename(ff) == "09_Material_list.xlsx"]
	fh <- ff[basename(ff) == "PTPV201203_JUMLA.xls"]

	r4 <- carobiner::read.excel(f4)
	r5 <- carobiner::read.excel(f5)
	r6 <- carobiner::read.excel(f6)
	r9 <- carobiner::read.excel(f9)
	rw <- carobiner::read.excel(fh, sheet="Weather data")

	## plot size and number of plants are in sheet "Installation"
	mother <- data.frame(r4, trial_id="mother", plot_area=5.4, rep=as.integer(r4$REP), OM_date="2013-04-03", fertilizer_date="2013-03-29",
		soil_pH=6.585, soil_SOM=2.705, soil_N_total=1444.4, soil_P=48.125, soil_K=72.35, soil_sand=69, soil_silt=25.5, soil_clay=5.5,
		soil_FC=0.175, soil_PWP=0.07, soil_bd=1.655, soil_Ksat=5.26)
	baby <- data.frame(r5, trial_id=paste0("baby_", r5$REP), plot_area=2.4, rep=1L, OM_date="2013-04-03", fertilizer_date="2013-04-03")
	soil <- data.frame(trial_id="baby_1", soil_pH=7.14, soil_SOM=5.58, soil_N_total=2786.4, soil_P=101.75, soil_K=239.4, soil_sand=59, soil_silt=31,
		soil_clay=10, soil_FC=0.21, soil_PWP=0.09, soil_bd=1.55, soil_Ksat=2.65)
	baby <- merge(baby, soil, by="trial_id", all.x=TRUE)
	r <- carobiner::bindr(mother, baby)

	d <- data.frame(
		trial_id = r$trial_id,
		plot_id = as.character(r$PLOT),
		rep = r$rep,
		variety_code = r$INSTN,
		treatment = r$INSTN,
		plot_area = r$plot_area,
		plant_density = r$NPH / r$plot_area * 10000,
		tuber_density = r$TNTP / r$plot_area * 10000,
		tuber_density_marketable = r$NMTP / r$plot_area * 10000,
		yield = r$TTYNA * 1000,
		yield_marketable = r$MTYNA * 1000,
		OM_date = r$OM_date,
		fertilizer_date = r$fertilizer_date,
		r[, grep("^soil_", names(r))]
	)

	parents <- data.frame(
		variety_code = r9[["Institutional number"]],
		female_parent = ifelse(is.na(r9[["Female Institutional number"]]), r9[["Female code"]], r9[["Female Institutional number"]]),
		male_parent = ifelse(is.na(r9[["Male Institutional number"]]), r9[["Male code"]], r9[["Male Institutional number"]])
	)
	storage <- data.frame(variety_code=r6$INSTN, storage_weight_loss=r6$PWL_SPT)

	d <- merge(d, parents, by="variety_code", all.x=TRUE)
	## one value for each clone, from the tubers of the mother trial
	d <- merge(d, storage, by="variety_code", all.x=TRUE)
	d$storage_weight_loss[d$trial_id != "mother"] <- NA

	d$variety <- d$variety_code
	d$variety[d$variety_code == "CIP390478.9"] <- "Tacna"
	d$variety[d$variety_code == "CIP800048"] <- "Desiree"
	d$variety_code[d$variety_code %in% c("Jumla Local", "Kufri Jyoti")] <- NA

	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$country <- "Nepal"
	## the zone and district at the time of the trial
	d$adm1 <- "Karnali"
	d$adm2 <- "Jumla"
	d$location <- "Chandannath"
	d$elevation <- 2330
	d$latitude <- 29.27
	d$longitude <- 82.18
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "LLM memory"
	d$planting_date <- "2013-04-03"
	d$harvest_date <- "2013-09-16"
	d$weeding_dates <- "2013-04-28"
	d$row_spacing <- 60
	d$plant_spacing <- 25
	d$fertilizer_type <- "urea;DAP;KCl"
	d$N_fertilizer <- 100
	d$P_fertilizer <- 100 / 2.29
	d$K_fertilizer <- 60 / 1.2051
	d$OM_used <- TRUE
	d$OM_type <- "unknown"
	d$OM_amount <- 20000
	d$on_farm <- d$trial_id != "mother"
	d$is_survey <- FALSE

	prec <- rw[["Rainfall (mm)"]]
	prec[is.na(prec) | prec == "Traces"] <- "0"
	wth <- data.frame(
		country = "Nepal",
		location = "Chandannath",
		station_id = "Jumla",
		latitude = 29.27,
		longitude = 82.18,
		elevation = 2330,
		geo_from_source = FALSE,
		date = as.character(as.Date(sprintf("2013-%02d-%02d", match(rw$Month, month.name), as.integer(rw$Day)))),
		prec = as.numeric(prec),
		tmin = rw[["Min. temperature"]],
		tmax = rw[["Max. temperature"]]
	)

	## 21 March: tmax is 0 and lower than tmin
	wth$tmax[wth$tmax < wth$tmin] <- NA

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
