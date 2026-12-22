# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data from: Using perennial groundcover crops to suppress weeds and thrips in the southeast cotton belt

This is digital research data corresponding to a published manuscript, Using perennial groundcover crops to suppress weeds and thrips in the southeast cotton belt, in Crop Science, Vol. 63 p. 3037 - 3050. Modern cotton production (Gossypium hirsutum L.) in the United States relies on chemical and physical inputs that increase the environmental and monetary costs of managing the crop. Perennial groundcover crops (PGCC) may reduce inputs by persisting in the interrow spaces of the cotton crop during summer months. A 2-year field study was conducted in Florence, SC, to evaluate growing PGCCs with cotton using a 4 × 4 Latin square consisting of four cover crop treatments: (1) a fallow, unplanted control, (2) annual ryegrass (Lolium multiflorum Lam.) monoculture, (3) a binary red clover (Trifolium pratense L.) and white clover (Trifolium repens L.) mixture, and (4) a trinary mixture of annual ryegrass, red clover, and white clover. Fallow and annual ryegrass treatments were killed with a burndown herbicide application, while treatments containing clovers were mowed. Plots were strip-tilled and planted with cotton in May each year. Interrow biomass, weed and thrips populations, and perennial clover populations were collected from June to October along with annual lint yields from cotton harvest in October.
"

notes <- "
	Trial conducted at Clemson University Pee Dee Research and Education Center, Florence, SC (on_farm = FALSE; coordinates from Figure 1).
	Planting (May) and harvest (October) months from abstract; annual cotton lint yield stored in d, monthly mean weed_density (plants/ha) in long.
	1990-2020 NOAA 30-year normals and missing Dec 2022 row excluded from wth.
	MISSING: yield_moisture, irrigated, and N/P/K fertilizer rates not reported.
	Not processed: Figure 2a & 2b: mixed summer interrow dry biomass (clovers + weeds in clover plots, weeds in ARG/Fallow; not cotton biomass).
	Not processed: Figures 4a, 4b & 5a, 5b and Figure 6a, 6b, 6c, & 6d: clover stand and thrips counts; Figure 7a & 7b: Seedcotton yield (lbs/ac) and Lint %.
"

	uri <- "doi:10.5061/dryad.c866t1gcs"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=NA,
		data_organization = "USDA-ARS;CLU",
		publication = "doi:10.1002/csc2.21048",
		project = NA,
		design = "Latin square",
		data_type = "experiment",
		treatment_vars = "cover_crop",
		response_vars = "yield;weed_density",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-09-11",
		carob_completion = 80,
		carob_effort = 2
	)

	f1 <- ff[basename(ff) == "PGCC_Manuscript_1_Dryad_Data.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet = "Figure 1", na = ".")
	r3 <- carobiner::read.excel(f1, sheet = "Figure 3a & 3b")
	r4 <- carobiner::read.excel(f1, sheet = "Figure 7a & 7b")

	# Field site coordinates from Figure 1: 34°18'34"N, 79°44'57"W
	lat <- carobiner::dms_to_dd(34, 18, 34, "N")
	lon <- carobiner::dms_to_dd(79, 44, 57, "W")

	mon <- c("January" = "01", "February" = "02", "March" = "03", "April" = "04",
		"May" = "05", "June" = "06", "July" = "07", "August" = "08",
		"September" = "09", "Sept" = "09", "October" = "10", "November" = "11", "December" = "12")
	cc_map <- c(
		"ARG+RC+WC" = "annual ryegrass;red clover;white clover",
		"RC+WC" = "red clover;white clover",
		"ARG" = "annual ryegrass",
		"Fallow" = "none"
	)

	# Weather: study years 2021-2022 only (exclude 1990-2020 normals and empty Dec 2022)
	r1m <- r1[r1$Year %in% c("2021", "2022"), ]
	wth <- data.frame(
		date = paste(r1m$Year, mon[r1m$Month], sep = "-"),
		prec = as.numeric(r1m$`Rainfall Total (mm)`),
		temp = as.numeric(r1m$`Avg Air Temp (C)`),
		tmax = as.numeric(r1m$`Max Air Temp (C)`),
		tmin = as.numeric(r1m$`Min Air Temp (C)`),
		location = "Florence",
		site = "Pee Dee Research and Education Center",
		adm1 = "South Carolina",
		country = "United States",
		geo_from_source = TRUE,
		latitude = lat,
		longitude = lon
	)
	wth <- wth[!is.na(wth$prec) | !is.na(wth$temp), ]

	# Annual cotton lint yield (plot x year)
	d <- data.frame(
		record_id = seq_len(nrow(r4)),
		year = as.integer(r4$Year),
		trial_id = paste0("Florence_", r4$Year),
		plot_id = as.character(r4$Plot),
		rep = as.integer(r4$Rep),
		treatment = r4$Treatment,
		cover_crop = unname(cc_map[r4$Treatment]),
		planting_date = paste0(r4$Year, "-05"),
		harvest_date = paste0(r4$Year, "-10"),
		yield = as.numeric(r4$`Lint Yield (kg/ha)`)
	)

	d$crop <- "cotton lint"
	d$yield_part <- "lint"
	d$yield_isfresh <- NA
	d$country <- "United States"
	d$adm1 <- "South Carolina"
	d$location <- "Florence"
	d$site <- "Pee Dee Research and Education Center"
	d$latitude <- lat
	d$longitude <- lon
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	# Monthly weed density (3 quadrats averaged per plot x month, plants/m2 -> plants/ha)
	d3 <- data.frame(
		year = c(2021L, 2022L)[as.integer(r3$Year)],
		plot_id = as.character(r3$Plot),
		date = paste(c(2021L, 2022L)[as.integer(r3$Year)], mon[r3$Month], sep = "-"),
		value = as.numeric(r3$`Weeds/m2`) * 10000
	)
	d3 <- aggregate(value ~ year + plot_id + date, data = d3, FUN = mean, na.rm = TRUE)
	d3 <- merge(d[, c("record_id", "year", "plot_id")], d3, by = c("year", "plot_id"))
	dlon <- data.frame(
		record_id = d3$record_id,
		date = d3$date,
		variable = "weed_density",
		value = d3$value
	)

	d$year <- NULL

	carobiner::write_files(path, meta, d, long = dlon, wth = wth, notes = notes)
}
