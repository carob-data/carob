# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within a plot and growth stage
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)
# SLA: specific leaf area (cm2/g)

carob_script <- function(path) {

"
Data on multi factorial treatments in Rabi sorghum for 2015-16 at Patancheru

Sequential observations of agronomicaly important traits during cropping season for Rabi Sorghum Crop during 2015 and 2016 season in ICRISAT Patancheru campus research fields.
"

issues <- "
	Moisture content of the grain is not given; leaves and stems appear to be dry weight
	Yields per ha are for three or four plants per plot times the plant density, not for a harvested area
	The same urea rate is given for low and high N (code N100-0), so N_fertilizer is NA for low N
	There are no plant samples for plot 152037
	The dates of soil sampling are not given; some of these plots are not in the experiment data
"

notes <- "
	Plot values are the mean of the plants at the final harvest; the plants are in the long data
	Panicle weights of zero for plants with grain, and stem weights of zero, are NA
	Leaf area is NA if it is far too small for the leaf weight (less than 10 cm2/g)
	Yields per ha of the high plant density were computed with the low density; they are corrected
	Panicle weight is the total minus the stover, because it was computed with another plant density
	One flowering date and one irrigation date are corrected from 2015 to 2016
	One plant is assigned to the plot that has its variety
	Extra plants at maturity (for nutrient analysis) are in the long data but not in the plot means
	Minimum and maximum relative humidity are switched in the weather data
	MISSING: plot area; irrigation method and amounts
	NOT PROCESSED: main stem and tiller data, grain number, harvest index, soil bulk density (has impossible values)
"

	uri <- "doi:10.21421/D2/IVTYAR"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;irrigation_fulfillment;N_fert_level;plant_density",
		response_vars = "yield;dmy_total;dmy_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Experiment.xls"]
	f2 <- ff[basename(ff) == "Growth&development.xls"]
	f3 <- ff[basename(ff) == "Plot details.xlsx"]
	f4 <- ff[basename(ff) == "Soil bulk density.xlsx"]
	f5 <- ff[basename(ff) == "Weather.xlsx"]

	r1 <- carobiner::read.excel.hdr(f1, skip=14, hdr=2, na=c("", "NA"), guess_max=5000)
	r2 <- carobiner::read.excel.hdr(f2, skip=7, hdr=4, na=c("", "NA"), guess_max=5000)
	r3 <- carobiner::read.excel(f3, fix_names=TRUE)
	r4 <- carobiner::read.excel(f4, fix_names=TRUE)
	r5 <- carobiner::read.excel(f5, fix_names=TRUE)

	### experiment, one row per plant
	r1 <- r1[!is.na(r1$X), ]
	# 2015-01-01 is one year too early
	r1$Flowering_date[as.character(r1$Flowering_date) == "2015-01-01"] <- as.POSIXct("2016-01-01", tz="UTC")
	e <- data.frame(
		plot_id = r1$X,
		variety = r1$X.1,
		# from "WW HD HN" to "WW HN HD", as in the other datasets
		treatment = gsub("(W[WS]) ([HL]D) ([HL]N)", "\\1 \\3 \\2", r1$X.2),
		# two of the HD plots have some plants with the density of LD (5.56)
		plant_density = ifelse(grepl("HD", r1$X.2), 11.11, 5.56) * 10000,
		latitude = r1$Latitude,
		longitude = r1$Longitude,
		flowering = as.numeric(as.Date(r1$Flowering_date)),
		maturity = as.numeric(as.Date(r1$Maturity_date))
	)
	# mean date of the plants in a plot
	d <- aggregate(e[, c("flowering", "maturity")], e[, c("plot_id", "variety", "treatment", "plant_density", "latitude", "longitude")], mean, na.rm=TRUE)
	d$flowering_date <- as.character(as.Date(round(d$flowering)))
	d$maturity_date <- as.character(as.Date(round(d$maturity)))
	d$flowering <- d$maturity <- NULL

	# the names of the columns are repeated below each replication
	r3 <- r3[grepl("^15", r3$Plot), ]
	p <- data.frame(
		plot_id = as.character(r3$Plot),
		rep = as.integer(r3$Rep)
	)
	d <- merge(d, p, by="plot_id", all.x=TRUE)

	# the same line has different names, also between the datasets of this series
	d$variety <- carobiner::replace_values(d$variety,
		c("K359W", "M35-1", "6008", "7001"),
		c("K 359 White", "M 35-1", "S35SG 06008", "S35SG 07001")
	)

	### management and location
	d$record_id <- 1:nrow(d)
	d$trial_id <- "2015-16"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Medak"
	d$location <- "Patancheru"
	d$site <- "BM8-B"
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$season <- "rabi"
	d$crop <- "sorghum"
	d$yield_part <- "grain"
	d$yield_moisture <- as.numeric(NA)
	d$yield_isfresh <- NA
	d$soil_type <- "Vertisol"
	d$row_spacing <- 60
	d$planting_date <- "2015-10-27"
	d$emergence_date <- "2015-11-02"
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(grepl("WS", d$treatment), "partial", "full")
	d$N_fert_level <- ifelse(grepl("HN", d$treatment), "high", "low")
	ww <- grepl("WW", d$treatment)
	d$irrigation_number <- ifelse(ww, 4L, 2L)
	# the last date is 2015-01-26 in the data; that is one year too early
	d$irrigation_dates <- ifelse(ww, "2015-10-30;2015-11-25;2015-12-27;2016-01-26", "2015-10-30;2015-11-25")
	d$fertilizer_type <- "MAP;urea"
	d$fertilizer_date <- "2015-10-23;2015-11-24"
	# 200 kg/ha ammonium phosphate (11-48-0) and 100 kg/ha urea. The same urea rate is given for LN, that cannot be right
	d$N_fertilizer <- ifelse(d$N_fert_level == "high", 200 * 0.11 + 100 * 0.46, NA)
	d$P_fertilizer <- 200 * 0.48 / 2.29
	d$K_fertilizer <- 0
	d$N_splits <- ifelse(d$N_fert_level == "high", 2L, NA)

	### destructive samples, one row per plant
	g <- data.frame(
		plot_id = as.character(r2$plot.ID_pl0t),
		growth_stage = r2$sampling,
		# "Day" is the day of the year
		date = as.character(as.Date("2015-12-31") + r2$Day - ifelse(r2$Day > 200, 365, 0)),
		yield = r2$Total.crop_grain_wt_.kg.ha,
		dmy_residue = r2$Total.crop_stover_wt_.kg.ha,
		dmy_total = r2$Total.crop_tot_biom_.kg.ha,
		dmy_leaves = r2$Total.crop_leaf_biomass_.kg.ha,
		dmy_stems = r2$Total.crop_stem_biomass_.kg.ha,
		dmy_panicle = r2$Total.crop_Pan_wt_.kg.ha,
		LAI = r2$Total.crop_lai_.m2.m2,
		SLA = r2$Total.crop_SLA_.cm2.g,
		tiller_number = r2$Total.crop_tillerNo_total_.per.plant,
		# from 50 to 1000 grains
		seed_weight = r2$Main.Stem_50.grain.mass_.g * 20
	)
	# yield per ha was computed with the density of LD (5.56 plants per m2) for all treatments
	hd <- grepl("HD", r2$treatment_treatment.combinations)
	v <- c("yield", "dmy_residue", "dmy_total", "dmy_leaves", "dmy_stems", "LAI")
	g[hd, v] <- g[hd, v] * 11.11 / 5.56
	# but panicle weight was computed with 11.11 in most rows
	i <- !is.na(g$dmy_panicle)
	g$dmy_panicle[i] <- (g$dmy_total - g$dmy_residue)[i]
	# a plant with the variety of another plot, in which one plant is missing
	g$plot_id[(g$plot_id == "151026") & (r2$Cultivar_short.name_genotype == "K359W")] <- "151028"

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
	i <- g$growth_stage == "Final har"
	m <- aggregate(g[i, v], g[i, "plot_id", drop=FALSE], mean, na.rm=TRUE)
	m[, v][is.na(m[, v])] <- NA
	m <- merge(m, aggregate(list(harvest_date=g$date[i]), g[i, "plot_id", drop=FALSE], max), by="plot_id")
	d <- merge(d, m, by="plot_id", all.x=TRUE)

	g$growth_stage <- carobiner::replace_values(g$growth_stage,
		c("Booting", "Final har", "Nutrition final harvest"),
		c("booting", "maturity", "maturity")
	)
	# some plant numbers are used twice in a plot
	g$plant_number <- ave(seq_along(g$plot_id), g$plot_id, g$growth_stage, FUN=seq_along)
	g$DAP <- as.integer(as.Date(g$date) - as.Date(d$planting_date[match(g$plot_id, d$plot_id)]))

	### soil moisture
	s <- data.frame(depth=r4$Depth.in.CM, fresh=r4$frswt, dry=r4$dry.wt, can=r4$can.wt, sample_id=as.character(r4$plot), date=as.character(NA))
	s$sample_id[s$sample_id == "153.137"] <- "153137"
	s$plot_id <- s$sample_id
	# the sampling date is not given
	s$growth_stage <- as.character(NA)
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
	# the names of the columns with maximum and minimum relative humidity are switched
	wth <- data.frame(
		country = "India",
		location = "Patancheru",
		date = as.character(as.Date(r5$Date)),
		prec = r5$Rain,
		# MJ to kJ
		srad = r5$Radiation * 1000,
		tmax = r5$Max.temp,
		tmin = r5$Min.temp,
		rhmx = r5$Min.RH,
		rhmn = r5$Max.RH
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
