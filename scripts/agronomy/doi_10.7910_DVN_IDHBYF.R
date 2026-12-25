# R script for "carob"
# license: GPL (>=3)

## ISSUES
# This is a compilation of published experiments. This script was moved from "survey"
# The spreadsheet has a row for each soil layer (and sampling date or position) of a treatment, and repeats the yield on each row.
#   Here there is one record for each treatment and season; the soil data are in the long table.
#
# Errors in the spreadsheet that were made by dragging a cell down in Excel (which adds 1 for each row):
#   Study 9 (Otsubo et al., 2012): the cultivars are IAC 15, IAC 16 and IAC 17. According to the paper it was IAC 15 for all treatments.
#   Study 10 (Devide et al., 2017): the yields with conventional tillage are 31.27, 32.27, 33.27, 34.27 and 35.27 t/ha for the five cover crops.
#      According to the paper the average was 31.27 (and 23.90 without tillage), and there are no yields by cover crop.
#      There are now two records instead of ten.
#   Study 8 (Byju et al., 2010): the cultivars are H-226, H-227, H-228, H-229 and H-229. This looks like the same error, and H-226 is used for all.
#      This could not be checked in the paper.
#
# Study 6 (Cavalieri et al., 2006) has the dry weight of the roots, according to the paper. The others have fresh weight.
# Study 4 (Oliveira et al., 2001): the averages of the two seasons are not used, because the two seasons are also included.
# Study 5 (Gabriel Filho et al., 2003): the records are averages for the planting depths, and averages for the plant spacing, of the same experiment
# Study 12 (Gobbi et al., 2022): the depth of the first bulk density without tillage in 2018/2019 should be 0-10 cm, not 10-20 cm (Table 4 of the paper)
# Study 4: the soil moisture has the same values as the microporosity, and is not used
# Clay content is only given as a range in studies 1, 3 and 7. See soil_clay_class
# Organic carbon is in g/dm3 in studies 4, 7, 10 and 11, and it is not included in soil_SOC. The value of study 4 (1.32 g/dm3) is very low; it is the same in the paper.
#
# The fertilizer rates and the locations are not in the spreadsheet; they are from the publications that could be accessed
#  (studies 1, 3, 4, 5, 6, 9, 10, 11 and 12). For the locations of studies 7, 8 and 13, only the state is known.
# The publication of study 2 has an error in the coordinates: 70°30'E should be 7°30'E

## NEW VARIABLES
# season_years: the season(s), as reported
# rain_year: mean annual precipitation of the site, mm
# temp_year: mean annual temperature of the site, C
# land_prep_description: description of the land preparation
# crop_history: land use before the experiment
# soil_clay_class: range of the clay content, g/kg, as reported (long table)
# soil_SOC_volume: soil organic carbon, g/dm3 (long table)
# soil_porosity: total porosity of the soil, % (long table)
# soil_macroporosity: volume of the macropores, % (long table)
# soil_microporosity: volume of the micropores, % (long table)
# soil_moisture_perc: gravimetric soil water content, % (long table)
# sampling_position: position of the soil sample relative to the rows (long table)
# sampling_month: number of months after planting that the soil was sampled (long table)


carob_script <- function(path) {
  
"Published data on soil tillage systems for cassava were systematized in an electronic spreadsheet. The tillage systems were implemented in different regions, climates, soils, land uses, cover crops, and crop management. This spreadsheet allows you to filter data by topics of interest, facilitating access, understanding, and use of information from the studies included in this systematization. (2023-06-26)"
 
	uri <- "doi:10.7910/DVN/IDHBYF"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "Embrapa",
		publication = NA,
		project = NA,
		data_type = "compilation",
		treatment_vars = "land_prep_method;cover_crop;previous_crop;planting_depth;row_spacing;herbicide_used",
		response_vars = "yield", 
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_date = "2025-05-27",
		carob_effort = NA,
		notes = NA,
		design = NA
	)
  
	f <- ff[basename(ff) == "Data_2023_06_27.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data")
	# many names are used more than once, so columns are selected by number. Check that these are the expected ones
	expected <- c(`1`="No. of study", `3`="Country", `8`="Crop season", `17`="Tillage", `20`="Depth", `23`="Clay", `28`="OC (g/kg)", 
				`35`="Bulk", `41`="Total porosity", `47`="Macroporosity", `53`="Microporosity", `60`="Moisture (kg/kg)", 
				`68`="Resistance in-row (MPa)", `69`="Resistance inter-row (MPa)", `71`="Cultivar", `76`="Yield", `77`="Reference")
	stopifnot(all(startsWith(names(r)[as.integer(names(expected))], expected)))

	num <- function(x) {
		x[x %in% c("na", "None")] <- NA
		as.numeric(x)
	}

	tillage <- c(
		"CT" = "conventional",
		"RT" = "reduced tillage",
		"MT" = "minimum tillage",
		"NT" = "none",
		# chisel plough or disc plough; flat bed or ridges
		"CP+FB" = "deep ploughing",
		"CP+RFM" = "deep ploughing;ridge tillage",
		"DP+FB" = "ploughing",
		"DP+RFM" = "ploughing;ridge tillage",
		"Farmer's practice" = "conventional;ridge tillage"
	)

	cover <- c(
		"None" = "none",
		"Jackbean (Canavalia ensiforinis) + Vigna sinensis" = "jack bean;cowpea",
		"Black oat (Avena strigosa)" = "black oats",
		"Oat (Avena sativa)" = "oats",
		"Black oat (Avena strigosa) + forage turnip (Raphanus sativus)" = "black oats;radish",
		"Sorghum (Sorghum bicolor)" = "sorghum",
		"Sunn hemp (Crotalaria juncea)" = "sunn hemp",
		"Sorghum + sunn hemp" = "sorghum;sunn hemp",
		"Urochloa decumbens" = "brachiaria",
		"Urochloa ruziziensis" = "brachiaria"
	)

	d <- data.frame(
		study = as.integer(r[[1]]),
		country = r$Country,
		adm1 = r$State,
		rain_year = num(r[[6]]),
		temp_year = num(r[[7]]),
		season = trimws(r[[8]]),
		crop_history = r[[9]],
		cover_crop = cover[r[[10]]],
		land_prep_description = trimws(r[[15]]),
		land_prep_traction = ifelse(r[[16]] == "Animal", "animal", NA),
		treatment = r$Tillage,
		land_prep_method = tillage[r$Tillage],
		soil_type = trimws(r$Soil),
		variety = trimws(r$Cultivar),
		spacing = r[[72]],
		planting_depth = r[[73]],
		harvest_months = r[[75]],
		yield = num(r[[76]]) * 1000,
		reference = gsub("[[:space:]]+", " ", trimws(r$Reference)),
		row.names = NULL
	)
	d$season[d$study == 9] <- "2000/2002"

	# averages of the two seasons that are also included
	keep <- !(d$study == 4 & grepl("mean", d$season))

	## errors in the spreadsheet, see ISSUES
	d$variety[d$variety == "na"] <- NA
	d$variety[d$study == 9] <- "IAC 15"
	d$variety[d$study == 8] <- "H-226"
	i <- d$study == 10
	d$yield[i & d$treatment == "CT"] <- 31270
	d$cover_crop[i] <- "sorghum;sunn hemp;brachiaria"

	# one record for each treatment and season
	d$record_id <- match(do.call(paste, d), unique(do.call(paste, d[keep, ])))
	record_id <- d$record_id

	### soil data. Texture, carbon and physical properties were sampled at different depths
	depth <- function(x) {
		x[x == "na"] <- NA
		x <- strsplit(x, "-")
		data.frame(
			depth_top = as.numeric(sapply(x, \(i) i[1])),
			depth_bottom = as.numeric(sapply(x, \(i) i[2]))
		)
	}

	clay <- r[[23]]
	is_range <- clay %in% c("151-350", "\u00b3 350")
	texture <- data.frame(record_id, depth(r[[20]]),
		soil_sand = num(r[[21]]) / 10,  # g/kg to %
		soil_silt = num(r[[22]]) / 10,
		soil_clay = num(ifelse(is_range, NA, clay)) / 10,
		soil_clay_class = ifelse(is_range, gsub("\u00b3 ", ">=", clay), NA)
	)
	texture <- texture[!is.na(texture$soil_clay) | is_range, ]

	carbon <- data.frame(record_id, depth(r[[25]]),
		soil_SOC = num(r[[28]]) / 10,   # g/kg to %
		soil_SOC_volume = num(r[[29]])
	)
	carbon <- carbon[!(is.na(carbon$soil_SOC) & is.na(carbon$soil_SOC_volume)), ]

	bd_depth <- r[[32]]
	# study 12, no tillage: the first layer (carbon at 0-10 cm) is 0-10 cm
	bd_depth[which(d$study == 12 & r[[25]] == "0-10")] <- "0-10"
	physical <- data.frame(record_id, depth(bd_depth),
		sampling_month = num(r[[30]]),
		sampling_position = tolower(r[[31]]),
		soil_bd = num(r[[35]]),
		soil_porosity = num(r[[41]]) * 100,
		soil_macroporosity = num(r[[47]]) * 100,
		soil_microporosity = num(r[[53]]) * 100,
		soil_moisture_perc = num(r[[60]]) * 100
	)
	# in study 8 the moisture of the 40-60 cm layer is labelled as 20-40 cm, but 20-40 cm has other values; the depth of the bulk density is used
	# in study 4 the moisture is a copy of the microporosity
	physical$soil_moisture_perc[d$study == 4] <- NA
	physical <- physical[!is.na(physical$soil_bd), ]

	resistance <- lapply(1:2, function(i) {
		data.frame(record_id, depth(r[[63]]),
			sampling_month = num(r[[30]]),
			sampling_position = c("in-row", "inter-row")[i],
			soil_penetration_resistance = num(r[[67+i]]) * 1000 # MPa to kPa
		)
	})
	resistance <- do.call(rbind, resistance)
	resistance <- resistance[!is.na(resistance$soil_penetration_resistance), ]

	# initial soil samples; and samples taken during the experiment
	initial <- merge(unique(texture), unique(carbon), by=c("record_id", "depth_top", "depth_bottom"), all=TRUE)
	during <- carobiner::bindr(physical, resistance)
	long <- carobiner::bindr(initial, unique(during))
	long <- long[!is.na(long$record_id), ]
	long <- long[order(long$record_id), ]

	### records
	d <- d[!is.na(d$record_id) & !duplicated(d$record_id), ]

	d$crop <- "cassava"
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	# dry weight
	i <- d$study == 6
	d$dmy_storage <- ifelse(i, d$yield, NA)
	d$yield[i] <- NA

	d$trial_id <- paste0("study_", d$study, ifelse(is.na(d$season), "", paste0("_", d$season)))
	d$adm1[d$country == "Nigeria"] <- "Abia"
	# study 9 has no tillage with and without glyphosate
	d$herbicide_used <- NA
	d$herbicide_used[grepl("^Chemical control of weeds", d$land_prep_description)] <- TRUE
	d$herbicide_used[grepl("^No chemical control of weeds", d$land_prep_description)] <- FALSE
	d$cover_crop_used <- d$cover_crop != "none"

	d$previous_crop <- NA_character_
	d$previous_crop[grepl("^Pasture", d$crop_history)] <- "pasture"
	d$previous_crop[grepl("^Cassava", d$crop_history)] <- "cassava"
	d$previous_crop[grepl("soybean for 3", d$crop_history)] <- "soybean"
	d$previous_crop[d$crop_history == "Maize"] <- "maize"
	d$previous_crop[d$crop_history == "Maize + Urochloa brizantha"] <- "maize;brachiaria"
	d$crop_history[d$crop_history == "Not informed"] <- NA

	# "1.0 x 0.6" is the distance between and within rows (m). Not used for double rows (three numbers)
	# the order is reversed in some studies ("0.6 x 1.0"), the largest number is the distance between the rows
	s <- lapply(strsplit(d$spacing, " [^0-9 ]+ "), \(i) if (length(i) == 2) sort(as.numeric(i)) else c(NA, NA))
	d$plant_spacing <- 100 * sapply(s, \(i) i[1])
	d$row_spacing <- 100 * sapply(s, \(i) i[2])
	# from the publication (the spreadsheet has no spacing)
	i <- d$study == 9
	d$plant_spacing[i] <- 70
	d$row_spacing[i] <- 90
	d$plant_density <- 100000000 / (d$plant_spacing * d$row_spacing)
	d$spacing <- NULL

	p <- d$planting_depth
	d$planting_depth <- NA_real_
	d$planting_depth[p %in% c("5", "10", "15")] <- as.numeric(p[p %in% c("5", "10", "15")])
	d$planting_depth[p %in% c("8-10")] <- 9
	d$planting_depth[d$study == 9] <- 10

	# season length (30.4 days per month); "8-9" is 8.5, and "<= 12" is not used
	m <- d$harvest_months
	m[m == "8-9"] <- "8.5"
	m[!grepl("^[0-9.]+$", m)] <- NA
	d$harvest_days <- round(as.numeric(m) * 30.4)
	d$harvest_months <- NULL

	# planting and harvest dates, from "Cycle" and "Crop season", and from the publications for studies 3, 9, 11 and 12
	dates <- data.frame(
		study = c(2, 2, 3, 4, 4, 5, 7, 7, 7, 7, 9, 11, 12, 12, 13),
		season = c("1981/1982", "1982/1983", NA, "1994/1995", "1996/1997", NA, "1999/2000", "2000/2001", "2001/2002", "2002/2003", 
			"2000/2002", "2014/2015", "2016/2017", "2018/2019", "2017-2018"),
		planting_date = c("1981-11", "1982-11", "1997", "1994-10", "1996-10", "1998-10", "1999-10", "2000-10", "2001-11", "2002-11", 
			"2000-11", "2014-09-15", "2016-07-20", "2018-08-07", "2017-05"),
		harvest_date = c("1982-08", "1983-08", "1998", "1995-07", "1997-07", "2000-04", "2000", "2001", "2002", "2003", 
			"2002-01", "2015-06-17", "2018-01-23", "2019-12-09", "2018-10")
	)
	d <- merge(d, dates, by=c("study", "season"), all.x=TRUE)

	# fertilizer (kg/ha), from the publications that could be accessed. P2O5 and K2O were converted to P and K
	P <- 0.436
	K <- 0.83
	fert <- data.frame(
		study = c(1, 3, 4, 9, 10, 11),
		N_fertilizer = c(40, 0, 0, 330 * 0.04, 40, 52),
		P_fertilizer = c(80 * P, 0, 0, 330 * 0.2 * P, 60 * P, NA),
		K_fertilizer = c(40 * K, 0, 0, 330 * 0.2 * K, 60 * K, 148 * K)
	)
	d <- merge(d, fert, by="study", all.x=TRUE)
	# study 12: urea and ammonium sulfate, single superphosphate, KCl
	i <- d$study == 12 & d$season == "2016/2017"
	d$N_fertilizer[i] <- 120 * 0.45
	d$P_fertilizer[i] <- 140 * 0.18 * P
	d$K_fertilizer[i] <- 190 * 0.6 * K
	i <- d$study == 12 & d$season == "2018/2019"
	d$N_fertilizer[i] <- 150 * 0.2
	d$P_fertilizer[i] <- 120 * 0.18 * P
	d$K_fertilizer[i] <- 180 * 0.6 * K

	geo <- data.frame(
		study = 1:13,
		location = c("Cruz das Almas", "National Root Crops Research Institute, Umudike", "Marechal C\u00e2ndido Rondon", "Araruna", 
			"Marechal C\u00e2ndido Rondon", "Araruna", NA, NA, "Gl\u00f3ria de Dourados", "Pindamonhangaba", "Alto Paran\u00e1", "Paranava\u00ed", NA),
		longitude = c(-39.1028, 7.548, -54.0242, -52.4958, -54.0242, -52.4958, -52.0502, 78.3955, -54.2167, -45.4617, -52.4333, -52.444, -46.6637),
		latitude = c(-12.675, 5.476, -24.533, -23.9319, -24.533, -23.9319, -24.6817, 11.0686, -22.4167, -22.9239, -23.0833, -23.092, -23.5531),
		geo_from_source = FALSE,
		geo_source = c("Wikipedia, Cruz das Almas", "publication (corrected)", "publication of study 5 (same municipality)", "Wikipedia, Araruna", 
			"publication", "Wikipedia, Araruna", "state only, source not recorded", "state only, source not recorded", 
			"publication", "Wikipedia, Pindamonhangaba", "publication", "publication", "state only, source not recorded")
	)
	d <- merge(d, geo, by="study", all.x=TRUE)
	d <- d[order(d$record_id), ]
	d$study <- NULL
	names(d)[names(d) == "season"] <- "season_years"

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- NA

	carobiner::write_files(path, meta, d, long=long)
}
