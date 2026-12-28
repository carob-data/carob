# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_regime: threshold at which the crop was irrigated ("full irrigation", "gs_max 0.15" or "gs_max 0.05")
# irrigation_depth: water applied in one irrigation (mm)
# stomatal_conductance: light-saturated stomatal conductance of a leaflet (mol H2O m-2 s-1)
# photosynthesis: net photosynthesis rate of a leaflet (umol CO2 m-2 s-1)
# fv_fm: photochemical efficiency of light-adapted leaflets (Fv'/Fm')
# PRI: photochemical reflectance index
# leaf_D13C: discrimination against 13C in leaves (per mil)
# tuber_D13C: discrimination against 13C in tubers (per mil)

## NEW VALUES
# insecticide_product: "cadusafos" (Rugby 10G; also a nematicide)
# OM_type: "sheep digestate"

carob_script <- function(path) {

"
Dataset for: The photosynthesis recovery, a key trait as indicator of an appropriate irrigation criteria in potato crop

Field experiment to compare physiological performance and crop yield among different water stress levels before and after rehidratation periods in UNICA potato variety, to test the reliability of photosynthesis recovery as key trait for indicate an appropriate irrigation criteria, under two irrigation types.
"

issues <- "
	LNLR9B gives the fertilizer rates as kg of product; Rinza et al. (2022) gives the same numbers as nutrient rates, which are used.
	The irrigation in weeks 1 to 3 differs from that in LNLR9B for the same plots.
"

notes <- "
	Potato with drip and furrow irrigation at three stomatal conductance thresholds; CIP, La Molina, July to October 2017.
	This is trial A of Rinza et al. (2022), and trial E1 of doi:10.21223/LNLR9B, which only has the treatment means.
	Yield is the last harvest (97 days, 6 plants per plot), converted with 3.7 plants/m2 (0.9 x 0.3 m; paper).
	The other 5 harvests, canopy cover, irrigation and leaf measurements are plot means in the long table.
	The replication is the block of 6 adjacent plots; each block has all treatments.
	Plot size, spacing, design, fertilizer and soil are from the paper; manure, pesticides and soil pH are from LNLR9B.
	Canopy cover above 100% (5 values) is set to NA; the fresh tuber weight 20.3.4 (one plant of plot 9, second harvest) is NA.
	The D13C at 50 to 90 days (second isotope sheet) is from one day before to 4 days after an irrigation.
	The coordinates of the experimental station agree with those in the paper (12.08 S, 76.95 W).
	NOT PROCESSED: separate Excel files of version 1; PAR in the weather data; weight of the isotope samples.
"

	uri <- "doi:10.21223/P3/Q4KNAN"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP",
		publication = "doi:10.3390/agronomy12122921",
		related_to = "overlaps:doi_10.21223_LNLR9B",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "irrigation_method;irrigation_regime",
		response_vars = "yield;yield_dry;ground_cover;stomatal_conductance;photosynthesis",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Photosynthesis recovery-2017_v2.xlsx"]

	r_eco <- carobiner::read.excel(f, sheet="Ecophysiology", na="NA")
	r_cc  <- carobiner::read.excel(f, sheet="Canopy cover", na="NA")
	r_iso <- carobiner::read.excel(f, sheet="Isotopes", na="NA")
	r_rec <- carobiner::read.excel(f, sheet="Revovery isotopes", na="NA")
	r_pri <- carobiner::read.excel(f, sheet="PRI", na="NA")
	r_irr <- carobiner::read.excel(f, sheet="Irrigation Vol", na="NA")
	r_har <- carobiner::read.excel(f, sheet="Harvest", na=c("NA", "20.3.4"))
	r_wth <- carobiner::read.excel(f, sheet="Weather", na="NA")

	# 0.9 x 0.3 m
	density <- 10000 / (0.9 * 0.3)

	# mean g/plant to kg/ha
	har <- aggregate(r_har[, c("fw-leaf", "fw-stem", "fw- root", "fw-tuber", "at", "dw-leaf", "dw-stem", "dw-root", "dw-tuber")],
		r_har[, c("plot", "dap")], mean, na.rm=TRUE)
	biomass <- data.frame(
		plot = har$plot,
		DAP = har$dap,
		fwy_leaves = har[["fw-leaf"]] * density / 1000,
		fwy_stems = har[["fw-stem"]] * density / 1000,
		fwy_roots = har[["fw- root"]] * density / 1000,
		fwy_storage = har[["fw-tuber"]] * density / 1000,
		dmy_leaves = har[["dw-leaf"]] * density / 1000,
		dmy_stems = har[["dw-stem"]] * density / 1000,
		dmy_roots = har[["dw-root"]] * density / 1000,
		dmy_storage = har[["dw-tuber"]] * density / 1000,
		tuber_density = har$at * density
	)

	# m3 per plot of 45 m2 to mm
	irrigation <- data.frame(
		plot = r_irr$plot,
		DAP = r_irr$dap,
		irrigation_depth = r_irr$IV / 45 * 1000
	)
	water <- aggregate(cbind(irrigation_amount=irrigation_depth, irrigation_number=1) ~ plot, data=irrigation, sum)

	last <- biomass[biomass$DAP == 97, ]
	final <- data.frame(
		plot = last$plot,
		yield = last$fwy_storage,
		yield_dry = last$dmy_storage,
		yield_moisture = 100 * (1 - last$dmy_storage / last$fwy_storage)
	)

	d <- unique(data.frame(
		plot = r_har$plot,
		irrigation_method = c(DR="drip", FU="furrow")[r_har$irrigation],
		irrigation_regime = c("full irrigation", "gs_max 0.15", "gs_max 0.05")[as.integer(r_har$treatment)]
	))
	d <- merge(d, water, by="plot")
	d <- merge(d, final, by="plot")

	d$irrigation_number <- as.integer(d$irrigation_number)
	d$treatment <- paste(d$irrigation_method, d$irrigation_regime, sep="; ")
	d$record_id <- as.integer(d$plot)
	d$plot_id <- as.character(d$plot)
	d$rep <- as.integer(ceiling(d$plot / 6))
	d$plot <- NULL

	d$trial_id <- "CIP_2017_A"
	d$country <- "Peru"
	d$adm1 <- "Lima"
	d$location <- "La Molina"
	d$site <- "CIP experimental station"
	d$latitude <- -12.076289
	d$longitude <- -76.948417
	d$elevation <- 244
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "LLM memory"

	d$crop <- "potato"
	d$variety <- "UNICA"
	d$yield_part <- "tubers"
	d$planting_date <- "2017-07-05"
	d$harvest_date <- "2017-10-10"
	d$plot_area <- 45
	d$row_spacing <- 90
	d$plant_spacing <- 30
	d$plant_density <- density

	d$irrigated <- TRUE
	d$irrigation_source <- "groundwater"

	# 180:100:160 kg/ha of N, P2O5 and K2O (Rinza et al. 2022)
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "AN;DAP;SOP"
	d$N_fertilizer <- 180
	d$P_fertilizer <- 100 * 0.4364
	d$K_fertilizer <- 160 * 0.8301
	d$N_splits <- 2L
	d$OM_used <- TRUE
	d$OM_type <- "sheep digestate"
	d$OM_amount <- 2109.7
	d$N_organic <- 2109.7 * 0.007

	d$seed_treatment <- "Vitavax 300"
	d$fungicide_used <- TRUE
	d$fungicide_product <- "benomyl;tebuconazole"
	d$insecticide_used <- TRUE
	d$insecticide_product <- "cadusafos;abamectin;imidacloprid;cyromazine"

	d$soil_texture <- "sandy loam"
	d$soil_sand <- 58
	d$soil_silt <- 25
	d$soil_clay <- 17
	d$soil_SOM <- 1.39
	d$soil_pH <- 7.63

	d$on_farm <- FALSE
	d$is_survey <- FALSE

	cover <- data.frame(plot = r_cc$plot, DAP = r_cc$DAP, ground_cover = r_cc$CC)
	cover$ground_cover[cover$ground_cover > 100] <- NA

	# means of (mostly) 3 plants
	eco <- aggregate(cbind(photosynthesis=Pn, stomatal_conductance=gs_max) ~ plot + dap, data=r_eco, mean)
	fv <- aggregate(list(fv_fm=r_eco[["Fv'/Fm'"]]), r_eco[, c("plot", "dap")], mean, na.rm=TRUE)
	fv <- fv[!is.nan(fv$fv_fm), ]
	eco <- merge(eco, fv, by=c("plot", "dap"), all=TRUE)
	pri <- aggregate(PRI ~ plot + dap, data=r_pri, mean)
	names(eco)[2] <- names(pri)[2] <- "DAP"

	iso <- data.frame(plot = r_iso$plot, DAP = r_iso$dap, part = tolower(r_iso$tm), D13C = r_iso$D13)
	rec <- data.frame(plot = r_rec$plot, DAP = r_rec$dap, leaf_D13C = r_rec$D13)
	leaf <- iso[iso$part == "leaf", c("plot", "DAP", "D13C")]
	names(leaf)[3] <- "leaf_D13C"
	# at 90 days there are two samples per plot
	leaf <- aggregate(leaf_D13C ~ plot + DAP, data=rbind(leaf, rec), mean)
	tuber <- iso[iso$part == "tuber", c("plot", "DAP", "D13C")]
	names(tuber)[3] <- "tuber_D13C"

	long <- merge(biomass, irrigation, by=c("plot", "DAP"), all=TRUE)
	long <- merge(long, cover, by=c("plot", "DAP"), all=TRUE)
	long <- merge(long, eco, by=c("plot", "DAP"), all=TRUE)
	long <- merge(long, pri, by=c("plot", "DAP"), all=TRUE)
	long <- merge(long, leaf, by=c("plot", "DAP"), all=TRUE)
	long <- merge(long, tuber, by=c("plot", "DAP"), all=TRUE)
	names(long)[names(long) == "plot"] <- "record_id"
	long$record_id <- as.integer(long$record_id)
	long$DAP <- as.integer(long$DAP)

	# hourly to daily
	r_wth$date <- sprintf("%d-%02d-%02d", as.integer(r_wth$Year), as.integer(r_wth$Month), as.integer(r_wth$Day))
	# mean direction of the wind, from the unit vectors
	r_wth$east <- sin(r_wth$Dir * pi / 180)
	r_wth$north <- cos(r_wth$Dir * pi / 180)
	wmean <- aggregate(r_wth[, c("Ta", "RH", "VPD", "WS", "Pa", "east", "north")], r_wth["date"], mean)
	wsum <- aggregate(r_wth[, c("SR", "PP", "Eo")], r_wth["date"], sum)
	wmin <- aggregate(r_wth[, c("Ta", "RH")], r_wth["date"], min)
	wmax <- aggregate(r_wth[, c("Ta", "RH")], r_wth["date"], max)

	wth <- data.frame(
		country = "Peru",
		location = "La Molina",
		latitude = -12.076289,
		longitude = -76.948417,
		date = wmean$date,
		temp = wmean$Ta,
		tmin = wmin$Ta,
		tmax = wmax$Ta,
		rhum = wmean$RH,
		rhmn = wmin$RH,
		rhmx = wmax$RH,
		# kPa to hPa
		vpd = wmean$VPD * 10,
		wspd = wmean$WS,
		wdir = (atan2(wmean$east, wmean$north) * 180 / pi) %% 360,
		pressure = wmean$Pa,
		# hourly W/m2 to kJ/m2 per day
		srad = wsum$SR * 3.6,
		prec = wsum$PP,
		ETo = wsum$Eo
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
