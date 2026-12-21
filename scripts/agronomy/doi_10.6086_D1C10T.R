# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data from: Water-conscious management strategies reduce per-yield irrigation and soil emissions of CO2, N2O, and NO in high-temperature forage cropping systems.

Agriculture produces large emissions of carbon dioxide (CO2), nitrous oxide (N2O), and nitric oxide (NO), especially in high-temperature agroecosystems, where management approaches for reducing these emissions are needed. A promising management solution to increase water infiltration and reduce trace gas emissions is subsurface drip irrigation, a method which increases rhizosphere access to water and nitrogenous fertilizers. In a multi-year field study, we compared per-yield irrigation and soil emissions for flood- and drip-irrigated field plots in southern California during two seasons and between two forage crops differing in fertilizer requirements: alfalfa (Medicago sativa L.) and sudangrass (Sorghum bicolor ssp. Sudanese). We monitored soil climate and emission responses to irrigation using a custom array of automated chambers connected to trace gas analyzers that measured gas fluxes continuously every 30 minutes. We found that, compared to flood-irrigated fields, drip irrigation in alfalfa increased yield by 7%, decreased irrigation demand by 11%, and decreased CO2 emissions by 59%, N2O by 14%, and NO by 27%. Drip irrigation in sudangrass increased yield by 6%, decreased irrigation by 68%, increased CO2 emissions by 3%, and decreased both N2O and NO emissions by 62%. In both crops, differences between irrigation types were strongest in the summer when flooded soil produced the largest pulses of N2O and NO relative to small drip-irrigated pulses. As agriculture continues to intensify in warmer climates, implementation of subsurface drip irrigation can help reduce agroecosystem contributions to climate change and air pollution while increasing crop yields.
"

issues <- "
	DRECfielddataREADME.docx does not specify the unit of FertilizerApplied (e.g. lbs per 0.2-acre plot vs kg/ha); verify exact N_fertilizer unit from doi:10.1016/j.agee.2022.107944.
	Verify baled forage moisture basis (yield_isfresh / yield_moisture) in doi:10.1016/j.agee.2022.107944.
"

notes <- "
	Fixed plot_area conversion from acres to m2 (* 4046.86 instead of * 0.404686 ha) and mapped TonPerAcre to yield (removing unknown fw_yield and duplicate fwy_total).
	Aggregated drecIrrigationFertilizationSchedule.csv per harvest growing period onto d (26 harvest cuttings, eliminating yield duplication across 87 irrigation events) and stored individual timed irrigation events in long format (dlong).
	Assigned UC Desert Research and Extension Center (Holtville, CA) coordinates (32.8117, -115.4461; geo_from_source = FALSE).
	Not processed: drecFluxes.txt and drecAUC_240hr.txt (automated chamber CO2, N2O, and NO trace-gas fluxes and 5-cm soil temp/moisture).
"

	uri <- "doi:10.6086/D1C10T"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=5, minor=NA,
		data_organization = "UCR; CSUEB; UIA", ##University of California, Riverside; California State University, East Bay; University of Iowa
		publication = "doi:10.1016/j.agee.2022.107944",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-07-06",
		design = NA,
		data_type = "experiment",
		treatment_vars = "irrigation_method",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "drecHarvest.csv"]
	f2 <- ff[basename(ff) == "drecIrrigationFertilizationSchedule.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	d1 <- data.frame(
		record_id = seq_len(nrow(r1)),
		crop = tolower(r1$Crop),
		season = ifelse(grepl("Early", r1$Season), "early wet", "late wet"),
		grow = gsub("\\s+", " ", trimws(r1$GrowPeriod)),
		planting_date = as.character(r1$Year),
		harvest_date = as.character(as.Date(r1$HarvestDate, format = "%m/%d/%Y")),
		irrigation_method = tolower(r1$Irrigation),
		yield = r1$TonPerAcre * 907.185 / 0.404686, # US short ton/acre -> kg/ha
		plot_area = r1$FieldAcres * 4046.86, # acres -> m2
		country = "United States",
		adm1 = "California",
		adm2 = "Imperial",
		location = "Holtville",
		site = "UC Desert Research and Extension Center",
		longitude = -115.4461,
		latitude = 32.8117,
		geo_from_source = FALSE,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		trial_id = paste(tolower(r1$Crop), r1$Year, ifelse(grepl("Early", r1$Season), "early", "late"), sep = "_"),
		yield_part = "aboveground biomass"
	)

	# Timed irrigation/fertigation events
	tstart <- as.POSIXct(r2$IrrigationTimeStart, format = "%m/%d/%Y %H:%M", tz = "UTC")
	tend <- as.POSIXct(r2$IrrigationTimeEnd, format = "%m/%d/%Y %H:%M", tz = "UTC")
	ev <- data.frame(
		crop = tolower(r2$Crop),
		planting_date = as.character(r2$Year),
		season = ifelse(grepl("Early", r2$Season), "early wet", "late wet"),
		grow = gsub("\\s+", " ", trimws(r2$GrowPeriod)),
		irrigation_method = tolower(r2$Irrigation),
		date = format(tstart, "%Y-%m-%d"),
		irrigation_start_time = format(tstart, "%H:%M"),
		irrigation_end_time = format(tend, "%H:%M"),
		# acre-feet applied / field acres = feet depth; * 304.8 -> mm
		irrigation_amount = (r2$TotalAcFtApplied / r2$FieldAcres) * 304.8,
		fertilizer_type = ifelse(grepl("NH3", r2$FertilizerType), "NH3",
			ifelse(grepl("UN32", r2$FertilizerType), "UAN", "none")),
		fertilizer_amount = r2$FertilizerApplied
	)

	# Aggregate irrigation & fertilizer per harvest period
	key_cols <- c("crop", "planting_date", "season", "grow", "irrigation_method")
	agg <- do.call(rbind, lapply(split(ev, interaction(ev[key_cols], drop = TRUE)), function(x) {
		ft <- unique(x$fertilizer_type[x$fertilizer_type != "none"])
		dts <- na.omit(x$date)
		data.frame(
			crop = x$crop[1],
			planting_date = x$planting_date[1],
			season = x$season[1],
			grow = x$grow[1],
			irrigation_method = x$irrigation_method[1],
			irrigation_number = as.integer(nrow(x)),
			irrigation_dates = if (length(dts) > 0) paste(dts, collapse = ";") else NA_character_,
			fertilizer_type = if (length(ft) > 0) paste(ft, collapse = ";") else "none",
			P_fertilizer = 0,
			K_fertilizer = 0
		)
	}))
	rownames(agg) <- NULL

	d <- merge(d1, agg, by = key_cols, all.x = TRUE, sort = FALSE)

	# Long table of individual timed irrigation events linked by record_id
	dlong <- merge(d[, c("record_id", key_cols)], ev[, c(key_cols, "date", "irrigation_start_time", "irrigation_end_time", "irrigation_amount")],
		by = key_cols, all.y = TRUE, sort = FALSE)
	dlong <- dlong[!is.na(dlong$record_id), c("record_id", "date", "irrigation_start_time", "irrigation_end_time", "irrigation_amount")]

	d$grow <- NULL
	d$crop <- carobiner::replace_values(d$crop, c("alfalfa", "sudangrass"), c("lucerne", "sudan grass"))

	carobiner::write_files(path, meta, d, long = dlong, issues=issues, notes=notes)
}


