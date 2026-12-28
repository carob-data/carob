# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within a plot and growth stage
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)
# SLA: specific leaf area (cm2/g)

carob_script <- function(path) {

"
Data on multi factorial treatments in Rabi Sorghum for 2018-19 at Patancheru, ICRISAT

Sequential observations of agronomical important traits during cropping season for Rabi Sorghum Crop during 2018 and 2019 season in ICRISAT Patancheru campus research fields. This dataset has the agronomic details of 18 sorghum genotypes. These 18 genotypes were subjected to 3 different treatment combinations which are well-watered high nitrogen high density (WW HN HD), well-watered high nitrogen low density (WW HN LD), water stress high nitrogen high density (WS HN HD). In well-watered treatment all the genotypes were replicated thrice and in water stress treatment plants were replicated 6 times. Plants were sampled at 3 different crop growth stages (6 weeks, booting and at maturity) in all the treatment combinations. At each stage leaf biomass, stem biomass and grain biomass (for the samples at maturity) were measured. All the agronomic practices like irrigation and fertilization, etc are provided. Soil sampling was done before sowing and after harvesting to know the soil moisture. Weather data and field layout are also provided. Four plants were selected in each plot and were observed for 50% flowering. At maturity these 4 plants per plot were harvested and panicles were threshed and total seed weight, 50 seed weight were recorded.
"

issues <- "
	Moisture content of the grain is not given; leaves and stems appear to be dry weight
	Yields per ha are for three or four plants per plot times the plant density, not for a harvested area
	The grade of the ammonium phosphate is not given; 11-52-0 (MAP) is assumed, as in 2013-14
	The location of the field is not given; the coordinates are for the ICRISAT farm in Patancheru
	There are 13 varieties in the data but 18 in the abstract
	Leaf and stem weight do not add up to stover weight for 43 plants at maturity
"

notes <- "
	Plot values are the mean of the plants at the final harvest; the plants are in the long data
	Panicle weights of zero for plants with grain, and stem weights of zero, are NA
	Leaf area is NA if it is far too small for the leaf weight (less than 10 cm2/g)
	There were two sowing dates
	Three impossible flowering dates are NA, and the year of one soil sampling date is corrected
	Bulk samples of about 20 plants are in the long data, without a plant number
	MISSING: irrigation amounts, except 40 mm for the first irrigation
	NOT PROCESSED: main stem and tiller data, grain number, harvest index, soil bulk density (has impossible values)
"

	uri <- "doi:10.21421/D2/LHM7NX"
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

	f1 <- ff[basename(ff) == "2.Experiment.xlsx"]
	f2 <- ff[basename(ff) == "1.Growth and development.xlsx"]
	f3 <- ff[basename(ff) == "4.Plot details.xlsx"]
	f4 <- ff[basename(ff) == "3.Soil bulk density.xlsx"]
	f5 <- ff[basename(ff) == "6.Weather.xlsx"]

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
		planting_date = as.character(as.Date(r1$Sowing.date, "%d-%m-%Y")),
		emergence_date = as.character(as.Date(r1$Emergence.date, "%d-%m-%Y")),
		flowering = as.numeric(as.Date(r1$Flowering.date, "%d-%m-%Y")),
		maturity = as.numeric(as.Date(r1$Maturity.date, "%d-%m-%Y"))
	)
	# 17-08-2019 and 18-12-2019 are not possible, and "29--2019" has no month
	e$flowering[r1$Flowering.date %in% c("17-08-2019", "18-12-2019")] <- NA
	# mean date of the plants in a plot
	d <- aggregate(e[, c("flowering", "maturity")], e[, c("plot_id", "variety", "treatment", "plant_density", "planting_date", "emergence_date")], mean, na.rm=TRUE)
	d$flowering_date <- as.character(as.Date(round(d$flowering)))
	d$maturity_date <- as.character(as.Date(round(d$maturity)))
	d$flowering <- d$maturity <- NULL

	p <- data.frame(
		plot_id = as.character(r3$Plot),
		rep = as.integer(r3$Rep)
	)
	d <- merge(d, p, by="plot_id", all.x=TRUE)

	# the same line has different names, also between the datasets of this series
	d$variety <- carobiner::replace_values(d$variety,
		c("M35-1", "csv 26", "Phule Anuradah (RSV 458)", "Phule Chitra (SPV 1546)", "Phule Revati (RSV 1006)"),
		c("M 35-1", "CSV 26", "Phule Anuradha", "Phule Chitra", "Phule Revati")
	)

	### management and location
	d$record_id <- 1:nrow(d)
	d$trial_id <- "2018-19"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Medak"
	d$location <- "Patancheru"
	d$site <- "BM8A"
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
	d$plot_area <- ifelse(grepl("LD", d$treatment), 8, 6) * 0.6 * 3
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(grepl("WS", d$treatment), "partial", "full")
	d$N_fert_level <- "high"
	ww <- grepl("WW", d$treatment)
	irri <- "2018-10-26;2018-11-06;2018-11-21"
	d$irrigation_number <- ifelse(ww, 5L, 3L)
	d$irrigation_dates <- ifelse(ww, paste0(irri, ";2019-01-14;2019-02-13"), irri)
	d$irrigation_method <- "flood"
	d$fertilizer_type <- "MAP;urea"
	d$fertilizer_date <- "2018-10-19;2018-11-20"
	# 200 kg/ha ammonium phosphate (grade not given, 11-52-0 as in 2013-14 is assumed) and 100 kg/ha urea
	d$N_fertilizer <- 200 * 0.11 + 100 * 0.46
	d$P_fertilizer <- 200 * 0.52 / 2.29
	d$K_fertilizer <- 0
	d$N_splits <- 2L

	### destructive samples, one row per plant
	g <- data.frame(
		plot_id = as.character(r2$Plot.id),
		growth_stage = r2$Sampling.type,
		# "Day" is the day of the year
		date = as.character(as.Date("2018-12-31") + r2$Day - ifelse(r2$Day > 200, 365, 0)),
		yield = r2$TC.grain.wt.ha,
		dmy_residue = r2$TC.stover.wt.ha,
		dmy_total = r2$TC.tot.biom.ha,
		dmy_leaves = r2$TC.leaf.biom.ha,
		dmy_stems = r2$TC.stem.biom.ha,
		dmy_panicle = r2$TC.pan.wt.ha,
		LAI = r2$TC.lai,
		SLA = r2$TC.sla,
		tiller_number = r2$TC.tot.tl.no,
		# from 50 to 1000 grains
		seed_weight = ifelse(is.na(r2$TC.50grain.mass), r2$MS.50grain.mass, r2$TC.50grain.mass) * 20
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

	bulk <- grepl("bulk", g$growth_stage, ignore.case=TRUE)
	g$growth_stage <- carobiner::replace_values(g$growth_stage,
		c("6 weeks bulk harvest", "Booting", "Booting bulk harvest", "Final harvest", "Final bulk harvest"),
		c("6 weeks", "booting", "booting", "maturity", "maturity")
	)
	# some plant numbers are used twice in a plot
	g$plant_number <- ave(seq_along(g$plot_id), g$plot_id, g$growth_stage, FUN=seq_along)
	# a bulk sample has the mean of about 20 plants
	g$plant_number[bulk] <- NA
	g$DAP <- as.integer(as.Date(g$date) - as.Date(d$planting_date[match(g$plot_id, d$plot_id)]))

	### soil moisture
	r4 <- r4[!is.na(r4$plot), ]
	s <- data.frame(depth=r4$depth, fresh=r4$frsh.wt, dry=r4$dry.wt, can=r4$can.wt, sample_id=r4$plot, date=as.character(as.Date(r4$sampling.dt, "%d-%m-%Y")))
	# samples taken before planting have the year 2019
	s$date[s$date == "2019-10-08"] <- "2018-10-08"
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
		date = as.character(as.Date(r5$Date, "%d-%m-%Y")),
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
