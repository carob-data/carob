# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within a plot and growth stage
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)
# SLA: specific leaf area (cm2/g)

carob_script <- function(path) {

"
Data on multi factorial treatments in Rabi sorghum for 2012-13 at Patancheru

Sequential observations of agronomicaly important traits during cropping season for Rabi Sorghum Crop during 2012 and 2013 season in ICRISAT Patancheru campus research fields.
"

issues <- "
	Moisture content of the grain is not given; leaves and stems appear to be dry weight
	Yields per ha are for three or four plants per plot times the plant density, not for a harvested area
	The plant density is 13.3 per m2 in the experiment data, but yields per ha were computed with 11.1
	The date of one urea application is only given as '30'
	The coordinates of the source are about 5 km north of those in the metadata of other datasets of this series
"

notes <- "
	Plot values are the mean of the plants at the final harvest; the plants are in the long data
	Panicle weights of zero for plants with grain, and stem weights of zero, are NA
	Leaf area is NA if it is far too small for the leaf weight (less than 10 cm2/g)
	Flowering dates before sowing are corrected with the day of the year that is also given
	Plants from border rows are removed
	One soil sample with an impossible dry weight is removed
	MISSING: plot area; irrigation amounts
	NOT PROCESSED: main stem and tiller data, grain number, harvest index, soil bulk density (has impossible values)
"

	uri <- "doi:10.21421/D2/CAVKGP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;irrigation_fulfillment",
		response_vars = "yield;dmy_total;dmy_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Experiment.xls"]
	f2 <- ff[basename(ff) == "Growth&development.xls"]
	f3 <- ff[basename(ff) == "Plot details.xlsx"]
	f4 <- ff[basename(ff) == "Soil bulkdensity.xls"]
	f5 <- ff[basename(ff) == "Weather.xlsx"]

	r1 <- carobiner::read.excel.hdr(f1, skip=11, hdr=2, na=c("", "NA"), guess_max=5000)
	r2 <- carobiner::read.excel.hdr(f2, skip=3, hdr=3, na=c("", "NA"), guess_max=5000)
	r3 <- carobiner::read.excel(f3, fix_names=TRUE)
	r4 <- carobiner::read.excel(f4, fix_names=TRUE)
	r5 <- carobiner::read.excel(f5, fix_names=TRUE)

	### experiment, one row per plant
	# some flowering dates are in November 2012, before the crop had leaves; the day of the year in the next column is good
	e <- data.frame(
		plot_id = as.character(r1$Plot),
		variety = r1$Entry,
		treatment = ifelse(r1$Trt == "Stress", "WS", "WW"),
		plant_density = r1$per.m2_plant_density.average * 10000,
		flowering = as.numeric(as.Date("2012-12-31")) + r1$Flowering_Julian.days,
		maturity = as.numeric(as.Date("2012-12-31")) + r1$Maturity_date
	)
	# mean date of the plants in a plot
	d <- aggregate(e[, c("flowering", "maturity")], e[, c("plot_id", "variety", "treatment", "plant_density")], mean, na.rm=TRUE)
	d$flowering_date <- as.character(as.Date(round(d$flowering)))
	d$maturity_date <- as.character(as.Date(round(d$maturity)))
	d$flowering <- d$maturity <- NULL

	# the second table in this sheet has all plots
	p <- data.frame(
		plot_id = as.character(r3$Plot.7),
		rep = as.integer(r3$Rep.8),
		block_id = paste(r3$Trt, r3$Rep.8, r3$Block, sep="-")
	)
	d <- merge(d, p, by="plot_id", all.x=TRUE)


	### management and location
	d$record_id <- 1:nrow(d)
	d$trial_id <- "2012-13"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Medak"
	d$location <- "Patancheru"
	d$site <- "BM8C"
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
	d$planting_date <- "2012-11-07"
	d$emergence_date <- "2012-11-13"
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(grepl("WS", d$treatment), "partial", "full")
	ww <- d$treatment == "WW"
	d$irrigation_number <- ifelse(ww, 4L, 2L)
	d$irrigation_dates <- ifelse(ww, "2012-11-09;2012-12-15;2013-01-18;2013-02-14", "2012-11-09;2012-12-15")
	d$irrigation_method <- "flood"
	d$fertilizer_type <- "DAP;urea"
	# there is another urea application, on day "30"
	d$fertilizer_date <- "2012-11-06;2012-12-12"
	# 200 kg/ha DAP and two times 100 kg/ha urea
	d$N_fertilizer <- 200 * 0.18 + 200 * 0.46
	d$P_fertilizer <- 200 * 0.201
	d$K_fertilizer <- 0
	d$N_splits <- 3L

	### destructive samples, one row per plant
	g <- data.frame(
		plot_id = r2$plot.ID,
		growth_stage = r2$Sample.Collection,
		# "Day" is the day of the year
		date = as.character(as.Date("2012-12-31") + r2$Day - ifelse(r2$Day > 200, 366, 0)),
		yield = r2$Total.crop_grain_wt_.Kg.ha,
		dmy_residue = r2$Total.crop_stover_wt_.Kg.ha,
		dmy_total = r2$Total.crop_tot_biom_.Kg.ha,
		dmy_leaves = r2$Total.crop_leaf_biomass_.Kg.ha,
		dmy_stems = r2$Total.crop_stem_biomass_.Kg.ha,
		dmy_panicle = r2$Total.crop_Pan_wt_.Kg.ha,
		LAI = r2$Total.crop_lai_.m2.m2,
		SLA = r2$Total.crop_SLA_.cm2.g,
		tiller_number = r2$Total.crop_tillerNo_total_.per.plant,
		# from 50 to 1000 grains
		seed_weight = r2$Total.crop_50.grain_mass_.g * 20
	)
	# border plants
	g <- g[g$plot_id != "BORDER", ]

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
	i <- g$growth_stage == "Final Harvest"
	m <- aggregate(g[i, v], g[i, "plot_id", drop=FALSE], mean, na.rm=TRUE)
	m[, v][is.na(m[, v])] <- NA
	m <- merge(m, aggregate(list(harvest_date=g$date[i]), g[i, "plot_id", drop=FALSE], max), by="plot_id")
	d <- merge(d, m, by="plot_id", all.x=TRUE)

	g$growth_stage <- carobiner::replace_values(g$growth_stage,
		c("3 weeks after sowing", "6 Weeks after sowing", "Booting", "Final Harvest"),
		c("3 weeks", "6 weeks", "booting", "maturity")
	)
	# some plant numbers are used twice in a plot
	g$plant_number <- ave(seq_along(g$plot_id), g$plot_id, g$growth_stage, FUN=seq_along)
	g$DAP <- as.integer(as.Date(g$date) - as.Date(d$planting_date[match(g$plot_id, d$plot_id)]))

	### soil moisture
	# one row for each weight and one column for each depth
	r4 <- r4[!is.na(r4$Location), ]
	depth <- grep("cm$", names(r4), value=TRUE)
	names(r4)[1] <- "weight"
	r4$weight <- tolower(gsub(" ", "", r4$weight))
	s <- data.frame(
		depth = rep(depth, each=6),
		fresh = as.numeric(unlist(r4[r4$weight %in% c("freshwt"), depth])),
		dry = as.numeric(unlist(r4[r4$weight == "drywt", depth])),
		can = as.numeric(unlist(r4[r4$weight == "canwt", depth])),
		sample_id = r4$Location[r4$weight == "drywt"],
		date = as.character(as.Date(r4$Date[r4$weight == "drywt"]))
	)
	s$depth <- gsub("X| *cm|\\.cm", "", gsub("\\.to\\.", "-", s$depth))
	s$growth_stage <- ifelse(s$sample_id == "121027", "after harvest", "before planting")
	s$plot_id <- ifelse(s$sample_id == "121027", s$sample_id, NA)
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
