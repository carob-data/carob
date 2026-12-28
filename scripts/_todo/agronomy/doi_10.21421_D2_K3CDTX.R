# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within a plot and growth stage
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)
# SLA: specific leaf area (cm2/g)

carob_script <- function(path) {

"
Data on multi factorial treatments in Rabi sorghum for 2013-14 at Patancheru

Sequential observations of agronomicaly important traits during cropping season for Rabi Sorghum Crop during 2013 and 2014 season in ICRISAT Patancheru campus research fields.
"

issues <- "
	Moisture content of the grain is not given; leaves and stems appear to be dry weight
	Yields per ha are for three or four plants per plot times the plant density, not for a harvested area
	Panicle weight and grain weight do not agree for some plants (grain heavier than the panicle)
	The location of the field is not given; the coordinates are for the ICRISAT farm in Patancheru
	Urea is 30 or 90 kg/ha in the data, but N30 and N90 in the treatment codes suggest kg N/ha
	The grade of the ammonium phosphate (11-52-0) is marked as not sure in the source
"

notes <- "
	Plot values are the mean of the plants at the final harvest; the plants are in the long data
	Panicle weights of zero for plants with grain, and stem weights of zero, are NA
	Leaf area is NA if it is far too small for the leaf weight (less than 10 cm2/g)
	Flowering dates in text, and one with day and month reversed, are corrected
	The sampling date of four plants at booting is corrected from 24 March to 31 January
	Three plants are assigned to the plot that has their variety, and two duplicates are removed
	MISSING: irrigation amounts
	NOT PROCESSED: main stem and tiller data, grain number, harvest index, soil bulk density (has impossible values)
"

	uri <- "doi:10.21421/D2/K3CDTX"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;irrigation_fulfillment;N_fertilizer;plant_density",
		response_vars = "yield;dmy_total;dmy_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Experiment.xls"]
	f2 <- ff[basename(ff) == "Growth&development.xls"]
	f3 <- ff[basename(ff) == "Plot details.xlsx"]
	f4 <- ff[basename(ff) == "Soil bulk density.xls"]
	f5 <- ff[basename(ff) == "Weather.xlsx"]

	r1 <- carobiner::read.excel.hdr(f1, skip=14, hdr=2, na=c("", "NA"), guess_max=5000)
	r2 <- carobiner::read.excel.hdr(f2, skip=6, hdr=3, na=c("", "NA"), guess_max=5000)
	r3 <- carobiner::read.excel(f3, fix_names=TRUE)
	r4 <- as.data.frame(readxl::read_excel(f4, col_names=FALSE, col_types="text", .name_repair="unique_quiet"))
	r5 <- carobiner::read.excel(f5, fix_names=TRUE)

	### experiment, one row per plant
	# flowering date is an Excel serial number or text such as "11 feb"
	flower <- r1$Flowering_date
	i <- grepl("feb", flower, ignore.case=TRUE)
	flower[i] <- as.numeric(as.Date(paste0("2014-02-", gsub("[^0-9]", "", flower[i]))) - as.Date("1899-12-30"))
	# 2014-12-02 is 12 February 2014 with the day and month reversed
	flower[flower == "41975"] <- "41682"
	e <- data.frame(
		plot_id = as.character(r1$PLOT),
		variety = r1$GENO,
		treatment = paste(r1$X, r1$TRT),
		plant_density = r1$per.m2_plant_density * 10000,
		flowering = as.numeric(as.Date(as.numeric(flower), origin="1899-12-30")),
		maturity = as.numeric(as.Date(r1$Maturity_date))
	)
	# mean date of the plants in a plot
	d <- aggregate(e[, c("flowering", "maturity")], e[, c("plot_id", "variety", "treatment", "plant_density")], mean, na.rm=TRUE)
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
		c("CRS1", "K359W", "K648", "M35-1", "S35 6008", "S35 6026", "S35 7001", "S35SG 6040"),
		c("CRS 1", "K 359 White", "K 648", "M 35-1", "S35SG 06008", "S35SG 06026", "S35SG 07001", "S35SG 06040")
	)

	### management and location
	d$record_id <- 1:nrow(d)
	d$trial_id <- "2013-14"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Medak"
	d$location <- "Patancheru"
	d$site <- "BM8-A"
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
	d$planting_date <- "2013-11-12"
	d$emergence_date <- "2013-11-17"
	d$plot_area <- 19.2
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(grepl("WS", d$treatment), "partial", "full")
	d$N_fert_level <- ifelse(grepl("HN", d$treatment), "high", "low")
	ww <- grepl("WW", d$treatment)
	d$irrigation_number <- ifelse(ww, 4L, 2L)
	d$irrigation_dates <- ifelse(ww, "2013-11-13;2013-12-18;2014-01-18;2014-03-01", "2013-11-13;2013-12-18")
	d$irrigation_method <- "flood"
	d$fertilizer_type <- "MAP;urea"
	d$fertilizer_date <- "2013-11-06;2013-12-16"
	# 200 kg/ha ammonium phosphate (11-52-0) and 30 (LN) or 90 (HN) kg/ha urea
	d$N_fertilizer <- 200 * 0.11 + ifelse(d$N_fert_level == "high", 90, 30) * 0.46
	d$P_fertilizer <- 200 * 0.52 / 2.29
	d$K_fertilizer <- 0
	d$N_splits <- 2L

	### destructive samples, one row per plant
	g <- data.frame(
		plot_id = r2$plot.ID,
		growth_stage = r2$sampling,
		# "Day" is the day of the year
		date = as.character(as.Date("2013-12-31") + r2$Day - ifelse(r2$Day > 200, 365, 0)),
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
	# rows without data and a repeated header
	g <- g[grepl("^13", g$plot_id), ]
	# four plants at booting with DAS 31 and date 24 March; that should be day 31 of the year
	g$date[(g$growth_stage == "Booting") & (g$date == "2014-03-24")] <- "2014-01-31"
	# plants with the variety (and treatment) of another plot, in which these plants are missing
	v <- r2$Cultivar_short.name[grepl("^13", r2$plot.ID)]
	g$plot_id[(g$plot_id == "132066") & (g$growth_stage == "Booting") & (v == "CRS 1")] <- "132065"
	g$plot_id[(g$plot_id %in% c("132109", "132110")) & (g$growth_stage == "Final Harvest") & (v == "R16")] <- "132108"
	# exact duplicates
	g <- unique(data.frame(g, plant=r2$plant.no[grepl("^13", r2$plot.ID)]))
	g$plant <- NULL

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
	v <- c("yield", "dmy_residue", "dmy_total", "dmy_leaves", "dmy_stems", "dmy_panicle", "tiller_number", "seed_weight")
	i <- g$growth_stage == "Final Harvest"
	m <- aggregate(g[i, v], g[i, "plot_id", drop=FALSE], mean, na.rm=TRUE)
	m[, v][is.na(m[, v])] <- NA
	m <- merge(m, aggregate(list(harvest_date=g$date[i]), g[i, "plot_id", drop=FALSE], max), by="plot_id")
	d <- merge(d, m, by="plot_id", all.x=TRUE)

	g$growth_stage <- carobiner::replace_values(g$growth_stage,
		c("3rd week", "6th week", "Booting", "Final Harvest"),
		c("3 weeks", "6 weeks", "booting", "maturity")
	)
	# some plant numbers are used twice in a plot
	g$plant_number <- ave(seq_along(g$plot_id), g$plot_id, g$growth_stage, FUN=seq_along)
	g$DAP <- as.integer(as.Date(g$date) - as.Date(d$planting_date[match(g$plot_id, d$plot_id)]))

	### soil moisture
	# blocks of samples that are below and next to each other. The sample_id or plot is in the header of each block
	s1 <- data.frame(r4[, c(1, 3:5)], sample_id=r4[[6]], date="2013-10-15")
	s2 <- data.frame(r4[, c(12, 14:16)], sample_id=ifelse(r4[[12]] == "PLOT NO", r4[[13]], NA), date="2014-04-11")
	names(s1)[1:4] <- names(s2)[1:4] <- c("depth", "fresh", "dry", "can")
	s <- rbind(s1, s2)
	# repeat the label of a block for all its rows
	s <- s[cumsum(!is.na(s$sample_id)) > 0, ]
	i <- !is.na(s$sample_id)
	s$sample_id <- s$sample_id[i][cumsum(i)]
	s <- s[grepl("^[0-9]+-[0-9]+$", s$depth), ]
	s$growth_stage <- ifelse(s$date == "2013-10-15", "before planting", "after harvest")
	s$plot_id <- ifelse(s$growth_stage == "after harvest", s$sample_id, NA)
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
		srad = r5$Solar.Radiation * 1000,
		tmax = r5$Max.Temp,
		tmin = r5$Min.Temp,
		rhmx = r5$Rel.Humidity1,
		rhmn = r5$Rel.Humidity2,
		# km/h to m/s
		wspd = r5$Wind.Velocity / 3.6,
		Epan = r5$Evap,
		sunshine_duration = r5$Bright.Sunshine
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
