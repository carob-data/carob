# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within a plot and growth stage
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)
# SLA: specific leaf area (cm2/g)

carob_script <- function(path) {

"
Data on multi factorial treatments in Rabi sorghum for 2014-15 at Patancheru

Sequential observations of agronomicaly important traits during cropping season for Rabi Sorghum Crop during 2014 and 2015 season in ICRISAT Patancheru campus research fields.
"

issues <- "
	Moisture content of the grain is not given; leaves and stems appear to be dry weight
	Yields per ha are for three or four plants per plot times the plant density, not for a harvested area
	The grade of the ammonium phosphate is not given; 11-52-0 (MAP) is assumed, as in 2013-14
	The same urea rate is given for low and high N, so N_fertilizer is NA for low N
	Leaf and stem weight do not add up to stover weight for 67 plants at maturity
	The coordinates of the source are about 5 km north of those in the metadata of other datasets of this series
"

notes <- "
	Plot values are the mean of the plants at the final harvest; the plants are in the long data
	Panicle weights of zero for plants with grain, and stem weights of zero, are NA
	Leaf area is NA if it is far too small for the leaf weight (less than 10 cm2/g)
	The date of the first fertilizer application is corrected from 2015 to 2014
	Two plants are assigned to the plot that has their variety; one other plant is removed
	The treatment names of plant samples at 3 weeks are wrong for some plots; the plot number is used
	MISSING: irrigation amounts
	NOT PROCESSED: main stem and tiller data, grain number, harvest index, soil bulk density (has impossible values)
"

	uri <- "doi:10.21421/D2/S4FIRW"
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
	f4 <- ff[basename(ff) == "Soil bulk density.xls"]
	f5 <- ff[basename(ff) == "Weather.xlsx"]

	r1 <- carobiner::read.excel.hdr(f1, skip=14, hdr=2, na=c("", "NA"), guess_max=5000)
	r2 <- carobiner::read.excel.hdr(f2, skip=6, hdr=3, na=c("", "NA"), guess_max=5000)
	r3 <- carobiner::read.excel(f3, fix_names=TRUE)
	r4 <- as.data.frame(readxl::read_excel(f4, col_names=FALSE, col_types="text", .name_repair="unique_quiet"))
	r5 <- carobiner::read.excel(f5, fix_names=TRUE)

	### experiment, one row per plant
	e <- data.frame(
		plot_id = as.character(r1$Plot),
		variety = r1$Genotype,
		treatment = paste(ifelse(r1$Trt == "Stress", "WS", "WW"), r1$Sub.Trt),
		plant_density = r1$per.m2_plant_density * 10000,
		flowering = as.numeric(as.Date(r1$Flowering_date)),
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
		c("K359W", "M35-1", "S35 6008", "S35 6026"),
		c("K 359 White", "M 35-1", "S35SG 06008", "S35SG 06026")
	)

	### management and location
	d$record_id <- 1:nrow(d)
	d$trial_id <- "2014-15"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Medak"
	d$location <- "Patancheru"
	d$site <- "BM8-C"
	d$longitude <- 78.27
	d$latitude <- 17.53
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
	d$planting_date <- "2014-11-04"
	d$emergence_date <- "2014-11-09"
	d$plot_area <- 14.4
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(grepl("WS", d$treatment), "partial", "full")
	d$N_fert_level <- ifelse(grepl("HN", d$treatment), "high", "low")
	ww <- grepl("WW", d$treatment)
	d$irrigation_number <- ifelse(ww, 4L, 2L)
	d$irrigation_dates <- ifelse(ww, "2014-11-05;2014-12-05;2015-01-09;2015-02-04", "2014-11-05;2014-12-05")
	d$irrigation_method <- "flood"
	d$fertilizer_type <- "MAP;urea"
	# the first date is 2015-10-31 in the data; that is one year too late
	d$fertilizer_date <- "2014-10-31;2014-12-08"
	# 150 kg/ha "AP" (grade not given, 11-52-0 as in 2013-14 is assumed) and 100 kg/ha urea
	# The same urea rate is given for LN and HN, that cannot be right
	d$N_fertilizer <- ifelse(d$N_fert_level == "high", 150 * 0.11 + 100 * 0.46, NA)
	d$P_fertilizer <- 150 * 0.52 / 2.29
	d$K_fertilizer <- 0
	d$N_splits <- ifelse(d$N_fert_level == "high", 2L, NA)

	### destructive samples, one row per plant
	g <- data.frame(
		plot_id = as.character(r2$plot.ID),
		growth_stage = r2$sampling,
		# "Day" is the day of the year
		date = as.character(as.Date("2014-12-31") + r2$Day - ifelse(r2$Day > 200, 365, 0)),
		yield = r2$Total.crop_grain_wt_.kg.ha,
		dmy_residue = r2$Total.crop_stover_wt_.kg.ha,
		dmy_total = r2$Total.crop_tot_biom_.kg.ha,
		dmy_leaves = r2$Total.crop_leaf_biomass_.kg.ha,
		dmy_stems = r2$Total.crop_stem_biomass_.kg.ha,
		dmy_panicle = r2$Total.crop_Pan_wt_.kg.ha,
		LAI = r2$Total.crop_lai_.m2.m2,
		SLA = r2$Total.crop_SLA_.cm2.g,
		# from 50 to 1000 grains
		seed_weight = r2$Main.Stem_50.grain.mass_.g * 20
	)
	# plants with the variety of another plot, in which one plant is missing; and one plant for which that plot is not clear
	g$plot_id[(g$plot_id == "141081") & (g$growth_stage == "booting") & (r2$Cultivar_short.name == "R16")] <- "141093"
	g$plot_id[(g$plot_id == "142088") & (g$growth_stage == "booting") & (r2$Cultivar_short.name == "Phule Vasudha")] <- "142086"
	g$plot_id[(g$plot_id == "142028") & (g$growth_stage == "booting") & (r2$Cultivar_short.name == "Phule Vasudha")] <- NA
	g <- g[!is.na(g$plot_id), ]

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
	i <- g$growth_stage == "final harvest"
	m <- aggregate(g[i, v], g[i, "plot_id", drop=FALSE], mean, na.rm=TRUE)
	m[, v][is.na(m[, v])] <- NA
	m <- merge(m, aggregate(list(harvest_date=g$date[i]), g[i, "plot_id", drop=FALSE], max), by="plot_id")
	d <- merge(d, m, by="plot_id", all.x=TRUE)

	g$growth_stage <- carobiner::replace_values(g$growth_stage,
		c("3rd week", "6th week", "final harvest"),
		c("3 weeks", "6 weeks", "maturity")
	)
	# some plant numbers are used twice in a plot
	g$plant_number <- ave(seq_along(g$plot_id), g$plot_id, g$growth_stage, FUN=seq_along)
	g$DAP <- as.integer(as.Date(g$date) - as.Date(d$planting_date[match(g$plot_id, d$plot_id)]))

	### soil moisture
	# blocks of samples that are below each other, first for plots at harvest, and then for sample_ids in the field before planting
	s <- r4[, 2:6]
	names(s) <- c("depth", "fresh", "dry", "can", "sample_id")
	i <- which(s$depth == "plot")
	s$sample_id[i] <- s$fresh[i]
	# repeat the label of a block for all its rows
	s <- s[cumsum(!is.na(s$sample_id)) > 0, ]
	i <- !is.na(s$sample_id)
	s$sample_id <- s$sample_id[i][cumsum(i)]
	s <- s[grepl("^[0-9]+-[0-9]+$", s$depth), ]
	s$plot_id <- ifelse(grepl("^14", s$sample_id), s$sample_id, NA)
	s$date <- ifelse(is.na(s$plot_id), "2014-10-31", "2015-03-30")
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
		date = as.character(as.Date(r5$Date.mm.dd.yyyy)),
		prec = r5$Rain.in.mm,
		# MJ to kJ
		srad = r5$Solar.Radiation.in.mj.per.m2 * 1000,
		tmax = r5$Max.Temp.in.oC,
		tmin = r5$Min.Temp.in.oC,
		rhmx = r5$Rel.Humidity1.at.07.hr.17min.in.percentage,
		rhmn = r5$Rel.Humidity2.at.14.hr.17.min.in.percentage,
		# km/h to m/s
		wspd = r5$Wind.Velocity.in.Kmph / 3.6,
		Epan = r5$Evap.in.mm,
		sunshine_duration = r5$Bright.Sunshine.in.Hrs
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
