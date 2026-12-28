# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within a plot and growth stage
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)
# SLA: specific leaf area (cm2/g)

carob_script <- function(path) {

"
Data on multi factorial treatments in Rabi sorghum for year 2011-2012 at Patancheru

Sequential observations of agronomicaly important traits during cropping season for Rabi Sorghum Crop during 2011 and 2012 season in ICRISAT Patancheru campus research fields.
"

issues <- "
	Moisture content of the grain is not given; leaves and stems appear to be dry weight
	Yields per ha are for three or four plants per plot times the plant density, not for a harvested area
	The grade of the ammonium phosphate is not given; 11-52-0 (MAP) is assumed, as in 2013-14
	The location of the field is not given; the coordinates are for the ICRISAT farm in Patancheru
	The irrigation dates are the same for both treatments, but WS is described as 'No supplemental irrigation'
	The dates of soil sampling are not given
"

notes <- "
	Two trials (introgression lines of S 35 and of R 16) use the same plot numbers; plot_id has both
	Plot values are the mean of the plants at the final harvest; the plants are in the long data
	Panicle weights of zero for plants with grain, and stem weights of zero, are NA
	Leaf area is NA if it is far too small for the leaf weight (less than 10 cm2/g)
	'Day' and 'DAS' are switched at maturity
	One plant with a plot number that does not exist (168) is assigned to plot 138, that has the same line
	One plant of K 260 in a plot of K 648 is removed
	Minimum and maximum relative humidity are switched in the weather data
	MISSING: harvested area; irrigation amounts
	NOT PROCESSED: main stem and tiller data, grain number, harvest index, soil bulk density (has impossible values)
"

	uri <- "doi:10.21421/D2/HVZ7PB"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = "alpha design with 6 incomplete blocks of 3 plots per replication",
		data_type = "experiment",
		treatment_vars = "variety;irrigation_fulfillment",
		response_vars = "yield;dmy_total;dmy_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Experiment.xls"]
	f2 <- ff[basename(ff) == "Complete Dataset.xls"]
	f3 <- ff[basename(ff) == "Plot details.xls"]
	f4 <- ff[basename(ff) == "Soil bulk density.xls"]
	f5 <- ff[basename(ff) == "Weather.xlsx"]

	r1 <- carobiner::read.excel.hdr(f1, skip=2, hdr=2, na=c("", "NA"), guess_max=5000)
	r2 <- carobiner::read.excel.hdr(f2, sheet="1.growth & development", skip=6, hdr=3, na=c("", "NA"), guess_max=5000)
	r3 <- carobiner::read.excel(f3, fix_names=TRUE)
	r4 <- as.data.frame(readxl::read_excel(f4, col_names=FALSE, col_types="text", .name_repair="unique_quiet"))
	r5 <- carobiner::read.excel(f5, fix_names=TRUE)

	### experiment, one row per plant
	# the lines with the S 35 background (and M 35-1) are one trial, the lines with the R 16 background (and B 35) are the other
	# the name of the variety identifies the trial in this sheet
	e <- data.frame(
		plot_id = paste0(ifelse(grepl("^S 35|^S35|^M 35", r1$GENO), "S35-", "R16-"), r1$PLOT),
		variety = r1$GENO,
		treatment = ifelse(r1$TRT == "Water stress", "WS", "WW"),
		plant_density = r1$per.m2_plant_Plant.density.per.m2 * 10000,
		flowering = as.numeric(as.Date(r1$Flowering.date)),
		maturity = as.numeric(as.Date(r1$Maturity.date))
	)
	# mean date of the plants in a plot
	d <- aggregate(e[, c("flowering", "maturity")], e[, c("plot_id", "variety", "treatment", "plant_density")], mean, na.rm=TRUE)
	d$flowering_date <- as.character(as.Date(round(d$flowering)))
	d$maturity_date <- as.character(as.Date(round(d$maturity)))
	d$flowering <- d$maturity <- NULL

	# plot code 6-S35-11-3-54 is background S35, replication 3, plot 54
	p <- data.frame(
		plot_id = gsub("^6-(S35|R16)-11-[0-9]-", "\\1-", r3$Plot),
		rep = as.integer(r3$Rep)
	)
	d <- merge(d, p, by="plot_id", all.x=TRUE)

	# the same line has different names, also between the datasets of this series
	d$variety <- carobiner::replace_values(d$variety,
		c("S 35", "R 16"),
		c("S35", "R16")
	)
	r6 <- carobiner::read.excel(ff[basename(ff) == "Genotype.xls"], skip=1, fix_names=TRUE)
	r6 <- r6[grepl("^stg", r6$STAY.GREEN.QTL), ]
	d$variety_traits <- paste("stay-green QTL", r6$STAY.GREEN.QTL)[match(gsub(" ", "", d$variety), gsub(" ", "", r6$name))]

	### management and location
	d$record_id <- 1:nrow(d)
	d$trial_id <- "2011-12"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Medak"
	d$location <- "Patancheru"
	d$site <- "BP 12A-1"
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
	d$planting_date <- "2011-10-13"
	d$emergence_date <- "2011-10-18"
	d$plot_area <- 9.6
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(grepl("WS", d$treatment), "partial", "full")
	# The irrigation dates are the same for both treatments. That cannot be right for the "Stress (No supplemental irrigation)" plots
	ww <- d$treatment == "WW"
	d$irrigation_number <- ifelse(ww, 5L, NA)
	d$irrigation_dates <- ifelse(ww, "2011-10-14;2011-11-01;2011-11-18;2011-12-10;2011-12-28", NA)
	d$irrigation_method <- ifelse(ww, "flood;sprinkler", NA)
	d$fertilizer_type <- "MAP;urea"
	d$fertilizer_date <- "2011-10-11;2011-11-08"
	# 150 kg/ha "AP" (grade not given, 11-52-0 as in 2013-14 is assumed) and 100 kg/ha urea
	d$N_fertilizer <- 150 * 0.11 + 100 * 0.46
	d$P_fertilizer <- 150 * 0.52 / 2.29
	d$K_fertilizer <- 0
	d$N_splits <- 2L

	### destructive samples, one row per plant
	g <- data.frame(
		plot_id = paste0(r2$background, "-", r2$plot.ID),
		growth_stage = r2$sampling,
		# "Day" is the day of the year
		date = as.character(as.Date("2011-12-31") + r2$Day - ifelse(r2$Day > 200, 365, 0)),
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
	# at maturity, "Day" and "DAS" are in each others column, "Day" is the days after sowing
	at <- r2$sampling == "At maturity"
	g$date[at] <- as.character(as.Date("2011-12-31") + r2$DAS[at])
	# plot 168 does not exist; this plant of S35SG 06038 is missing from plot 138
	g$plot_id[g$plot_id == "S35-168"] <- "S35-138"
	# a fifth plant, of another variety, in a plot of K 648
	g <- g[!(g$plot_id == "R16-75" & r2$Cultivar_short.name == "K260"), ]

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
	i <- g$growth_stage == "At maturity"
	m <- aggregate(g[i, v], g[i, "plot_id", drop=FALSE], mean, na.rm=TRUE)
	m[, v][is.na(m[, v])] <- NA
	m <- merge(m, aggregate(list(harvest_date=g$date[i]), g[i, "plot_id", drop=FALSE], max), by="plot_id")
	d <- merge(d, m, by="plot_id", all.x=TRUE)

	g$growth_stage <- carobiner::replace_values(g$growth_stage,
		c("3 Weeks after sowing", "6 Weeks after sowing", "Booting", "At maturity"),
		c("3 weeks", "6 weeks", "booting", "maturity")
	)
	# some plant numbers are used twice in a plot
	g$plant_number <- ave(seq_along(g$plot_id), g$plot_id, g$growth_stage, FUN=seq_along)
	g$DAP <- as.integer(as.Date(g$date) - as.Date(d$planting_date[match(g$plot_id, d$plot_id)]))

	### soil moisture
	# blocks of samples that are below and next to each other. The sample_id or plot is above each block
	s1 <- data.frame(r4[, 1:5], label=ifelse(is.na(r4[[1]]), r4[[2]], r4[[1]]))
	s2 <- data.frame(r4[, 13:17], label=r4[[13]])
	names(s1) <- names(s2) <- c("depth", "can_nr", "fresh", "dry", "can", "sample_id")
	s <- rbind(s1, s2)
	s$sample_id[!grepl("WEST|EAST|MIDDLE|CONTROL|STRESS", s$sample_id)] <- NA
	# repeat the label of a block for all its rows
	s <- s[cumsum(!is.na(s$sample_id)) > 0, ]
	i <- !is.na(s$sample_id)
	s$sample_id <- s$sample_id[i][cumsum(i)]
	s <- s[grepl("^[0-9]+-[0-9]+$", s$depth), ]
	s$date <- as.character(NA)
	s$growth_stage <- ifelse(grepl("CONTROL|STRESS", s$sample_id), "after harvest", "before planting")
	s$plot_id <- ifelse(s$growth_stage == "after harvest", gsub("^(R16|S35).* ([0-9]+)( .*|$)", "\\1-\\2", s$sample_id), NA)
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
		srad = r5$Radn * 1000,
		tmax = r5$MaxT,
		tmin = r5$MinT,
		rhmx = r5$MinRH,
		rhmn = r5$MaxRH
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
