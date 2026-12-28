# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within a plot and growth stage
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)
# SLA: specific leaf area (cm2/g)

carob_script <- function(path) {

"
Data on multi factorial treatments in Rabi Sorghum for 2017-18 in Plant Quarantine E2, Patancheru, ICRISAT

Sequential observations of agronomical important traits during cropping season for Rabi Sorghum Crop during 2017 and 2018 season in ICRISAT Patancheru campus research fields at Plant Quarantine E2 field. This dataset includes the research on the evaluation of 31 genotypes of Sorghum. Out of these 31 entries, 5 genotypes were studied in detail for the plant growth dynamics for which sequential sampling was done at different stages of plant growth like at 6 weeks (vegetative) stage, flowering and at maturity. At each stage leaf biomass, stem biomass and grain biomass (for the samples at maturity) were measured. Leaf area was measured for the samples that were taken at 6 weeks and flowering stages with the help this specific leaf area was calculated. For the rest of the 26 genotypes date of fifty percent flowering was recorded and were harvested at maturity. For all the samples that were harvested at maturity, panicles were threshed, total grain weight, 50 grain weight were recorded.
"

issues <- "
	Moisture content of the grain is not given; leaves and stems appear to be dry weight
	Yields per ha are for three or four plants per plot times the plant density, not for a harvested area
	The grade of the ammonium phosphate is not given; 11-52-0 (MAP) is assumed, as in 2013-14
	The location of the field is not given; the coordinates are for the ICRISAT farm in Patancheru
	There is no flowering date for 242 plants with full irrigation (it was the sowing date)
	The replication is not given for 26 plots with full irrigation
	Leaf and stem weight do not add up to stover weight for 112 plants
	The irrigation method is not given; one irrigation amount (5) has no unit
"

notes <- "
	Plot values are the mean of the plants at the final harvest; the plants are in the long data
	Panicle weights of zero for plants with grain, and stem weights of zero, are NA
	Leaf area is NA if it is far too small for the leaf weight (less than 10 cm2/g)
	Twelve plants of SE32 had no grain with water stress; these are real zeros
	MISSING: plot area
	NOT PROCESSED: main stem and tiller data, grain number, harvest index, soil bulk density (has impossible values)
"

	uri <- "doi:10.21421/D2/7M3MZT"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = NA,
		project = "ACIAR CIM/2007/120",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;irrigation_fulfillment;plant_density",
		response_vars = "yield;dmy_total;dmy_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "2.Experiment-1.xlsx"]
	f2 <- ff[basename(ff) == "1.Growth and development-1.xlsx"]
	f3 <- ff[basename(ff) == "4.Plot details-1.xlsx"]
	f4 <- ff[basename(ff) == "3.Soil bulk density-1.xlsx"]
	f5 <- ff[basename(ff) == "6.Weather-1.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na=c("", "NA"), guess_max=5000)
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na=c("", "NA"), guess_max=5000)
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na=c("", "NA"))
	r4 <- carobiner::read.excel(f4, fix_names=TRUE, na=c("", "NA"))
	r5 <- carobiner::read.excel(f5, fix_names=TRUE, na=c("", "NA"))

	### experiment, one row per plant
	e <- data.frame(
		plot_id = as.character(r1$Plot),
		variety = r1$Genotype,
		treatment = r1$TRT,
		plant_density = r1$Plant.density * 10000,
		flowering = as.numeric(as.Date(r1$Flowering.date, "%d-%m-%Y")),
		maturity = as.numeric(as.Date(r1$Maturity.date, "%d-%m-%Y"))
	)
	# the sowing date was entered as the flowering date for the WW plots
	e$flowering[r1$Flowering.date == r1$Sowing.date] <- NA
	# mean date of the plants in a plot
	d <- aggregate(e[, c("flowering", "maturity")], e[, c("plot_id", "variety", "treatment", "plant_density")], mean, na.rm=TRUE)
	d$flowering[is.nan(d$flowering)] <- NA
	d$flowering_date <- as.character(as.Date(round(d$flowering)))
	d$maturity_date <- as.character(as.Date(round(d$maturity)))
	d$flowering <- d$maturity <- NULL

	p <- data.frame(
		plot_id = as.character(r3$Plot),
		rep = as.integer(r3$Rep)
	)
	d <- merge(d, p, by="plot_id", all.x=TRUE)


	### management and location
	d$record_id <- 1:nrow(d)
	d$trial_id <- "2017-18"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Medak"
	d$location <- "Patancheru"
	d$site <- "Plant Quarantine E2"
	d$longitude <- 78.275
	d$latitude <- 17.511
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 4000
	d$geo_source <- "LLM memory"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$season <- "rabi"
	d$crop <- "sorghum"
	d$yield_part <- "grain"
	d$yield_moisture <- as.numeric(NA)
	d$yield_isfresh <- NA
	d$soil_type <- "Vertisol"
	d$row_spacing <- 60
	d$planting_date <- "2017-11-22"
	d$emergence_date <- "2017-11-28"
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(grepl("WS", d$treatment), "partial", "full")
	ww <- grepl("WW", d$treatment)
	irri <- "2017-11-24;2017-11-30;2017-12-12;2018-01-06;2018-01-23;2018-02-08;2018-02-26"
	d$irrigation_number <- ifelse(ww, 10L, 7L)
	d$irrigation_dates <- ifelse(ww, paste0(irri, ";2018-03-10;2018-03-22;2018-04-06"), irri)
	d$fertilizer_type <- "MAP;urea"
	d$fertilizer_date <- "2017-11-20;2018-01-05;2018-02-24"
	# 200 kg/ha ammonium phosphate (grade not given, 11-52-0 as in 2013-14 is assumed) and two times 100 kg/ha urea
	d$N_fertilizer <- 200 * 0.11 + 200 * 0.46
	d$P_fertilizer <- 200 * 0.52 / 2.29
	d$K_fertilizer <- 0
	d$N_splits <- 3L

	### destructive samples, one row per plant
	g <- data.frame(
		plot_id = as.character(r2$Plot.id),
		growth_stage = r2$Sampling.type,
		# "Day" is the day of the year
		date = as.character(as.Date("2017-12-31") + r2$Day - ifelse(r2$Day > 200, 365, 0)),
		yield = r2$TC.grain.wt.ha,
		dmy_residue = r2$TC.stover.wt.ha,
		dmy_total = r2$TC.tot.biom.ha,
		dmy_leaves = r2$TC.leaf.biom.ha,
		dmy_stems = r2$TC.stem.biom.ha,
		dmy_panicle = r2$TC.pan.wt.ha,
		LAI = r2$TC.lai,
		SLA = r2$TC.sla,
		# from 50 to 1000 grains
		seed_weight = r2$MS.50grain.mass * 20
	)

	# zero weights of parts that must have been there are missing values, and then so are the totals
	i <- which(g$dmy_panicle == 0 & g$yield > 0)
	g[i, c("dmy_panicle", "dmy_total")] <- NA
	i <- which(g$dmy_panicle > 0 & g$yield == 0)
	g$yield[i] <- NA
	i <- which(g$dmy_stems == 0)
	g[i, c("dmy_stems", "dmy_residue", "dmy_total")] <- NA
	# leaf area that is far too small for the leaf weight
	i <- which(g$SLA < 10)
	g[i, c("LAI", "SLA")] <- NA

	# plot means of the plants at the final harvest
	v <- c("yield", "dmy_residue", "dmy_total", "dmy_leaves", "dmy_stems", "dmy_panicle", "seed_weight")
	i <- g$growth_stage == "Final harvest"
	m <- aggregate(g[i, v], g[i, "plot_id", drop=FALSE], mean, na.rm=TRUE)
	m[, v][is.na(m[, v])] <- NA
	m <- merge(m, aggregate(list(harvest_date=g$date[i]), g[i, "plot_id", drop=FALSE], max), by="plot_id")
	d <- merge(d, m, by="plot_id", all.x=TRUE)

	g$growth_stage <- carobiner::replace_values(g$growth_stage,
		c("Sixth week", "Flowering", "Final harvest"),
		c("6 weeks", "flowering", "maturity")
	)
	# some plant numbers are used twice in a plot
	g$plant_number <- ave(seq_along(g$plot_id), g$plot_id, g$growth_stage, FUN=seq_along)
	g$DAP <- as.integer(as.Date(g$date) - as.Date(d$planting_date[match(g$plot_id, d$plot_id)]))

	### soil moisture
	r4 <- r4[!is.na(r4$plot), ]
	s <- data.frame(depth=r4$depth, fresh=r4$frsh.wt, dry=r4$dry.wt, can=r4$can.wt, sample_id=r4$plot, date=as.character(as.Date(r4$sampling.dt, "%d-%m-%Y")))
	s$plot_id <- ifelse(grepl("^1[0-9]+$", s$sample_id), s$sample_id, NA)
	s$growth_stage <- ifelse(is.na(s$plot_id), "before planting", "after harvest")
	s[, c("fresh", "dry", "can")] <- lapply(s[, c("fresh", "dry", "can")], as.numeric)
	s$soil_GWC <- (s$fresh - s$dry) / (s$dry - s$can)
	# typos in the weights
	s$soil_GWC[s$soil_GWC < 0.01 | s$soil_GWC > 0.6] <- NA
	s <- s[!is.na(s$soil_GWC), ]
	s$depth_top <- as.numeric(gsub("-.*", "", s$depth))
	s$depth_bottom <- as.numeric(gsub(".*-", "", s$depth))
	s <- s[, c("plot_id", "sample_id", "growth_stage", "date", "depth_top", "depth_bottom", "soil_GWC")]

	long <- carobiner::bindr(g, s)
	long$trial_id <- d$trial_id[1]
	# samples for positions in the field do not have a record_id
	long$record_id <- d$record_id[match(long$plot_id, d$plot_id)]

	### weather
	wth <- data.frame(
		country = "India",
		location = "Patancheru",
		date = as.character(as.Date(r5$Date)),
		prec = r5$Rain,
		# MJ to kJ
		srad = r5$Radn * 1000,
		tmax = r5$MaxT,
		tmin = r5$MinT,
		rhmx = r5$MaxRH,
		rhmn = r5$MinRH
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
