# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# hh_farm_workers: number of household members that work in agriculture (as in other surveys; checked: hh_size, hh_adult_men)
# years_farming: number of years that the head of the household has been farming (checked: age, years_cultivated)
# stress_area_perc: part of the plot that was affected by stress, % (checked: stress, drought_stress, flood_stress)

carob_script <- function(path) {

"
Nepal Rice Crop Cut and Survey Data 2016

The major objectives of this rice crop cuts and survey were to: (i) identify major rice yield determinants in western terai districts of Nepal and (ii) to identify major determinants that describe the variability in rice yield across farms thereby linking with farm characteristics and socio-economic gradients.

This study uses Remote Sensing (RS) data particularly the NDVI (Normalized Difference Vegetative Index) value extracted from LandSat satellite images in each of the six districts (Kanchanpur, Kailali, Bardiya, Banke, Kapilbastu and Rupandehi). In each of the districts samples were selected randomly by stratifying the NDVI values into four quartiles of the bell curve. The inputs use were asked for the largest rice grown plot of 1052 households. A set of 126 households participated in optional modules to get detailed data on irrigation dynamics, weed management and socio-economic parameters. The optional module is accompanied by crop cuts in three quadrants of each plot with 2*2=4 m2 area.
"

issues <- "
	The farmer's yield and the yield of the crop cuts are not strongly correlated (r = 0.54).
	Kanchanpur has 18 fields without biomass; most have the same yield or moisture for all quadrats (probably the mean).
	The zinc fertilizer is not specified; ZnSO4 with 21% Zn is assumed, as in hdl:11529/10549035.
	For 11 of the 126 households the urea by application does not add up to the total; the total is used.
	'Sarju bahun' is taken as Sarju 52, and 'Swarna sab' as Swarna Sub1; this is an interpretation (6 fields).
	Karati (two farmers) is not a known herbicide; the product is unknown.
"

notes <- "
	One record for each household, with the management of its largest rice plot in the 2016 monsoon season.
	yield is the harvest of the plot reported by the farmer. The long table has the crop cuts of 126 plots.
	This is as in the later surveys in the same districts (hdl:11529/10549035).
	The crop cuts have three quadrats (rep) of 4 m2, with the moisture of the grain and the fresh aboveground biomass.
	1076010 and 1076011 have the same crop cuts and location; only used for 1076011.
	Quadrat 2 of 1091003 has 58% grain in the fresh biomass (14 to 17% in the other two); yield is NA.
	Areas are in kattha (30 per ha) or bigha (1.5 per ha); these factors are in the data.
	Coordinates are of the plot for the crop cuts, and of the household for the others. NDVI (Landsat) is for the same place.
	Five households with villages and coordinates in Kapilbastu had Kanchanpur or Rupandehi as district; corrected.
	Three coordinates (28.68, 80.37) are far outside of the district; these are now the median of the village or district.
	planting_date is the start of the nursery. For the one field with direct seeding it is the date of seeding.
	Dates of fertilizer, irrigation, weeding and herbicides were given as days after transplanting.
	These dates, and age, education, income and depth of the well are only known for the 126 households with crop cuts.
	Shallow and deep tube wells are both 'tube well'.
	irrigation_number includes the irrigation for puddling. Rice is not irrigated if there was no irrigation this year.
	Manure was in local units; the farmers gave the weight (kg) of each unit.
	hh_income is the sum of ten sources of income (before expenses).
	NOT PROCESSED: next crop, NDVI from MODIS, prices of fertilizer, wages, expenses, sources of information.
	NOT PROCESSED: irrigation in previous years, pump ownership, plans to buy equipment, CSISA messages.
	MISSING: the names of the farmers were removed by the authors; seed rate, pesticides, land preparation.
"

	uri <- "hdl:11529/10968"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=3,
		project = "CSISA",
		publication = NA,
		data_organization = "CIMMYT",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Robert Hijmans",
		carob_date = "2024-01-27",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	r1 <- carobiner::read.dta(ff[basename(ff) == "01_Identificationmm.dta"], FALSE)
	r2 <- carobiner::read.dta(ff[basename(ff) == "02_Hhinformationmm.dta"], FALSE)
	r3 <- carobiner::read.dta(ff[basename(ff) == "03_Ricelargeplotinfomm.dta"], FALSE)
	r4 <- carobiner::read.dta(ff[basename(ff) == "04_Fertzapplymm.dta"], FALSE)
	r5 <- carobiner::read.dta(ff[basename(ff) == "05_Fertzapplydetailom.dta"], FALSE)
	r6 <- carobiner::read.dta(ff[basename(ff) == "06_Irrigationmm.dta"], FALSE)
	r7 <- carobiner::read.dta(ff[basename(ff) == "07_Irrigatiodetailom.dta"], FALSE)
	r8 <- carobiner::read.dta(ff[basename(ff) == "08_Weedmgmtmm.dta"], FALSE)
	r9 <- carobiner::read.dta(ff[basename(ff) == "09_Weedmgmtdetailom.dta"], FALSE)
	r10 <- carobiner::read.dta(ff[basename(ff) == "10_Riceproductivitymm.dta"], FALSE)
	r11 <- carobiner::read.dta(ff[basename(ff) == "11_Socioeconomicsom.dta"], FALSE)
	r12 <- carobiner::read.dta(ff[basename(ff) == "12_Incomeexpensesom.dta"], FALSE)
	r13 <- carobiner::read.dta(ff[basename(ff) == "13_Ricecropcutom.dta"], FALSE)

	# modules for all households
	r <- merge(r1, r2, by="hhid")
	r <- merge(r, r3, by="hhid")
	r <- merge(r, r4, by="hhid")
	r <- merge(r, r6, by="hhid")
	r <- merge(r, r8, by="hhid")
	r <- merge(r, r10, by="hhid")
	# optional modules, for 126 households
	r <- merge(r, r5, by="hhid", all.x=TRUE)
	r <- merge(r, r7, by="hhid", all.x=TRUE)
	r <- merge(r, r9, by="hhid", all.x=TRUE)
	r <- merge(r, r11, by="hhid", all.x=TRUE)
	r <- merge(r, r12, by="hhid", all.x=TRUE)
	r <- merge(r, r13, by="hhid", all.x=TRUE)

	ha <- r$q201_largestplotarea / r$q125_lluha
	districts <- c("Banke", "Bardiya", "Kailali", "Kanchanpur", "Kapilbastu", "Rupandehi")

	d <- data.frame(
		hhid = as.character(r$hhid),
		trial_id = as.character(r$hhid),
		country = "Nepal",
		adm1 = c("Lumbini", "Lumbini", "Sudurpashchim", "Sudurpashchim", "Lumbini", "Lumbini")[r$q112_dist],
		adm2 = districts[r$q112_dist],
		location = carobiner::fix_name(r$q113_villagename, "title"),
		latitude = ifelse(is.na(r$q42_gpslat_cc), r$q117_gpslat, r$q42_gpslat_cc),
		longitude = ifelse(is.na(r$q43_gpslong_cc), r$q118_gpslong, r$q43_gpslong_cc),
		geo_from_source = TRUE,
		NDVI = ifelse(is.na(r$q414_ccndvilandsat), r$q1110_hhndvilandsat, r$q414_ccndvilandsat),
		is_survey = TRUE,
		on_farm = TRUE,
		sex = c("male", "female")[r$q301_hhhgender],
		age = r$q303_agehhh,
		education_years = r$q304_hhheducation,
		occupation = c("farming", "other")[r$q302_occupation],
		years_farming = r$q305_farmingyrs,
		hh_size = r$q121_nohhmembers,
		hh_farm_workers = r$q122_meminvag,
		hh_income = rowSums(r[, c("q321_hhiremmitance", "q322_hhibusiness", "q323_hhiservices", "q324_hhinonaglabor", "q325_hhiaglabor",
			"q326_otherfarmincome", "q327_kharifriceincome", "q328_otcropsincome", "q329_lvskincome", "q3210_fishery")]),
		currency = "NPR",
		farmland = r$q123_landholding / r$q125_lluha,
		cropland = r$q126_cultiland / r$q125_lluha,
		market_distance = r$q307_marketdist, # km
		field_size = ha,
		soil_texture = c("coarse", "medium", "fine")[r$q202_soiltype],
		land_type = c("upland", "medium land", "lowland", "very lowland")[r$q204_landtype],
		previous_crop = tolower(r$q203_prevcrop),
		season = "kharif",
		crop = "rice",
		variety = r$q206_varname,
		variety_type = c("hybrid", "improved", "landrace", NA)[r$q205_varietytype],
		seed_source = c("own production", "market", "other")[r$q2012_seedsource],
		planting_method = ifelse(r$q207_cropestd == 1, "transplanting", "line sowing"),
		planting_date = as.character(as.Date(r$q2014_nurestdate, "%m/%d/%Y")),
		transplanting_date = as.character(as.Date(r$q2015_transplantdate, "%m/%d/%Y")),
		harvest_date = as.character(as.Date(r$q2105_harvestdate, "%m/%d/%Y")),
		row_spacing = r$q208_linesowspacing, # cm
		seed_rate = r$q209_ifdsrseedr / ha, # kg, for the plot
		OM_used = r$q2016_fymom == 1,
		OM_type = ifelse(r$q2016_fymom == 1, c("farmyard manure (dry)", "farmyard manure (wet)")[r$q2017_fymtype], "none"),
		OM_amount = ifelse(r$q2016_fymom == 1, r$q2018_fymamount * r$q2020_fymweightconvert / ha, 0),
		fertilizer_used = r$q211_fertzapply == 1,
		irrigated = r$q241_irrigaccess == 1 & !(r$q244_noirrigrice %in% 0),
		irrigation_number = as.integer(ifelse(r$q241_irrigaccess == 1, r$q244_noirrigrice, 0)),
		irrigation_lifting = c("motorized pump", "electric pump")[r$q253_pumpenergysource],
		well_depth = r$q251_depthtubewell * 0.3048, # feet
		weed_severity = c("low", "medium", "high")[r$q281_weedensity],
		weeding_done = r$q282_weedcontrol == 1,
		weeding_method = ifelse(r$q282_weedcontrol == 1, c("manual", "herbicide", "manual;herbicide")[r$q283_weedcmethod], "none"),
		weeding_times = as.integer(r$q291_nomanulaweed),
		herbicide_used = r$q283_weedcmethod %in% 2:3,
		herbicide_times = as.integer(r$q296_herbnotimes),
		stress = r$q2102_stresstype,
		stress_area_perc = ifelse(r$q2101_stress == 1, r$q2104_perstessplot, 0),
		yield = r$q2106_yieldkg / ha,
		yield_part = "grain",
		yield_isfresh = TRUE,
		crop_cut = FALSE
	)

	# there is no nursery for the field with direct seeding
	i <- r$q207_cropestd != 1
	d$planting_date[i] <- d$transplanting_date[i]
	d$transplanting_date[i] <- NA
	d$transplanting_days <- as.numeric(as.Date(d$transplanting_date) - as.Date(d$planting_date))

	## codes with more than one option, such as "1 3"
	stress <- c("flood", "drought", "pests", "disease", "weeds")
	d$stress <- sapply(strsplit(d$stress, " "), function(i) paste(stress[as.integer(i)], collapse=";"))
	d$stress[r$q2101_stress == 2] <- "none"

	# 8 is other; a pond, a deep tube well, or a pumpset without the source
	source <- ifelse(grepl("8", r$q242_irrigsources), paste(r$q242_irrigsources, tolower(r$q243_ifirrigotsourcespfy)), r$q242_irrigsources)
	irr <- cbind(
		ifelse(grepl("1", source), "river", NA),
		ifelse(grepl("2", source), "canal", NA),
		ifelse(grepl("3|pond", source), "pond", NA),
		ifelse(grepl("4|5|6|7|tube", source), "groundwater", NA)
	)
	d$irrigation_source <- apply(irr, 1, function(i) paste(na.omit(i), collapse=";"))
	d$irrigation_source[!d$irrigated] <- "none"
	# shallow or deep
	d$well_type <- ifelse(grepl("4|5|6|7|tube", source), "tube well", NA)

	other <- c("India"="India", "Neighbour"="other farmer", "Cooprative"="cooperative", "Agriculture service centre"="agriculture service center",
		"Ag service center"="agriculture service center", "Krishi karyalaya"="agriculture service center")
	i <- r$q2012_seedsource == 3
	d$seed_source[i] <- other[r$q2013_seedsourceotspecify[i]]

	## previous crop
	prev <- gsub("spring-rice", "rice", gsub("lathyrus", "grass pea", gsub("mung", "mung bean", gsub("fallow", "none", d$previous_crop))))
	prev <- gsub(" *, *| ", ";", gsub("grass pea", "grass_pea", gsub("mung bean", "mung_bean", prev)))
	d$previous_crop <- gsub("_", " ", gsub("chickpea;chickpea", "chickpea", prev))

	## different spellings of the same variety
	v <- trimws(d$variety)
	v[grepl("^Radha ?4$", v)] <- "Radha 4"
	v[v == "Radha9"] <- "Radha 9"
	v[v == "Chaite4"] <- "Chaite 4"
	v[v %in% c("Surju", "Sarjo", "Surjo")] <- "Sarju"
	v[v %in% c("Sarju bahun", "Sarjubahun")] <- "Sarju 52"
	v[v %in% c("Sampuran", "Sampurdan")] <- "Sampurna"
	v[v == "Silky"] <- "Silki"
	v[v == "Jhappa"] <- "Jhapa"
	v[v == "Kaberi"] <- "Kabeli"
	v[v == "Mahin"] <- "Maheen"
	v[v == "Supermoti"] <- "Super moti"
	v[v %in% c("Golden saba", "Golden sawa", "Goldensaba")] <- "Golden saba"
	v[v %in% c("Swarna sab", "Swarnasab")] <- "Swarna Sub1"
	v[v %in% c("Sama mansuli", "Samamansuli", "Sava mansuli", "Sawa mansuli", "Saba mansuli")] <- "Samba Mahsuri"
	v[v == "Mansuli"] <- "Mahsuri"
	v <- gsub("^Suk[kh]+a ?([0-9])", "Sukkha \\1", v)
	v[v == "Unknown"] <- NA
	d$variety <- v

	## fertilizer: kg for the plot, and NA if the product was not used
	kg <- r[, c("q213_ureakg", "q214_dapkg", "q216_sspkg", "q215_mopkg", "q218_znkg")]
	names(kg) <- c("urea", "DAP", "SSP", "KCl", "ZnSO4")
	kg[is.na(kg)] <- 0
	d$fertilizer_type <- apply(kg > 0, 1, function(i) paste(names(kg)[i], collapse=";"))
	d$fertilizer_type[!d$fertilizer_used] <- "none"
	d$fertilizer_amount <- rowSums(kg) / ha
	d$N_fertilizer <- (kg$urea * 0.46 + kg$DAP * 0.18) / ha
	d$P_fertilizer <- (kg$DAP * 0.201 + kg$SSP * 0.07) / ha
	d$K_fertilizer <- kg$KCl * 0.498 / ha
	d$Zn_fertilizer <- kg$ZnSO4 * 0.21 / ha

	## dates, from the number of days after transplanting (or seeding)
	start <- as.Date(ifelse(is.na(d$transplanting_date), d$planting_date, d$transplanting_date))
	basal <- rowSums(r[, c("q222_ureakgbasal", "q223_dapkgbasal", "q224_mopkgbasal", "q227_znkgbasal")], na.rm=TRUE) > 0
	fert <- cbind(ifelse(basal, 0, NA), r$q2215_td1ureadast, r$q2232_td2ureadast, r$q2249_td3ureadast)
	fert[, 2:4][r[, c("q2214_td1ureakg", "q2231_td2ureakg", "q2248_td3ureakg")] == 0] <- NA
	irrig <- as.matrix(r[, c("q262_irrig1dast", "q263_irrig2dast", "q264_irrig3dast", "q265_irrig4dast", "q266_irrig5dast", "q267_irrig6dast",
		"q268_irrig7dast", "q269_irrig8dast", "q2610_irrig9dast", "q2611_irrig10dast")])
	weed <- as.matrix(r[, c("q292_mweed1dast", "q293_mweed2dast", "q294_mweed3dast")])
	d$fertilizer_date <- apply(matrix(as.character(start + fert), nrow=nrow(d)), 1, function(i) paste(unique(na.omit(i)), collapse=";"))
	d$irrigation_dates <- apply(matrix(as.character(start + irrig), nrow=nrow(d)), 1, function(i) paste(unique(na.omit(i)), collapse=";"))
	d$weeding_dates <- apply(matrix(as.character(start + weed), nrow=nrow(d)), 1, function(i) paste(unique(na.omit(i)), collapse=";"))
	for (v in c("fertilizer_date", "irrigation_dates", "weeding_dates")) d[[v]][d[[v]] == ""] <- NA
	d$herbicide_dates <- as.character(start + r$q298_herbapplydast)

	nbasal <- rowSums(r[, c("q222_ureakgbasal", "q223_dapkgbasal")], na.rm=TRUE) > 0
	d$N_splits <- as.integer(nbasal + rowSums(!is.na(fert[, 2:4])))
	d$N_splits[is.na(r$q221_fertzmodule)] <- NA

	d$herbicide_product <- c("Nomini gold"="bispyribac-sodium", "Basalin"="fluchloralin", "Butachlor"="butachlor",
		"Karati"="unknown", "Dont know"="unknown")[r$q297_herbname]
	d$herbicide_product[!d$herbicide_used] <- "none"

	## households in Kapilbastu that had another district
	i <- d$hhid %in% c("1099064", "1099139", "1071112", "1071017", "1071168")
	d$adm1[i] <- "Lumbini"
	d$adm2[i] <- "Kapilbastu"
	d$location <- gsub("^K Gorusingee$|^Gorusinghe$", "Gorusinge", gsub("^K Gotihawa$", "Gotihawa", gsub("^Bavani$", "Babani", d$location)))

	## coordinates that are not in the district
	bad <- d$hhid %in% c("1081055", "1084112", "1084104")
	xy <- c("latitude", "longitude")
	village <- aggregate(d[!bad, xy], d[!bad, c("adm2", "location")], stats::median)
	names(village)[3:4] <- c("vlat", "vlon")
	district <- aggregate(d[!bad, xy], d[!bad, "adm2", drop=FALSE], stats::median)
	names(district)[2:3] <- c("dlat", "dlon")
	d <- merge(d, village, by=c("adm2", "location"), all.x=TRUE)
	d <- merge(d, district, by="adm2", all.x=TRUE)
	bad <- d$hhid %in% c("1081055", "1084112", "1084104")
	d$latitude[bad] <- ifelse(is.na(d$vlat), d$dlat, d$vlat)[bad]
	d$longitude[bad] <- ifelse(is.na(d$vlon), d$dlon, d$vlon)[bad]
	d$geo_from_source[bad] <- FALSE
	d$geo_source <- NA
	d$geo_source[bad] <- ifelse(is.na(d$vlat), "median of the district", "median of the village")[bad]
	d$NDVI[bad] <- NA
	d$vlat <- d$vlon <- d$dlat <- d$dlon <- NULL

	## crop cuts; weight of the grain in g and of the biomass in kg for 4 m2
	r13 <- r13[r13$hhid != 1076010, ]
	dlong <- data.frame(
		hhid = as.character(r13$hhid),
		rep = rep(1:3, each=nrow(r13)),
		crop_cut = TRUE,
		plot_area = 4,
		yield = c(r13$q45_q1yieldgm, r13$q48_q2yieldgm, r13$q411_yieldgm) * 2.5,
		yield_moisture = c(r13$q46_q1grainmoist, r13$q49_q2grainmoist, r13$q412_q3grainmoist),
		fwy_total = c(r13$q44_q1tagbkg, r13$q47_q2tagbkg, r13$q410_q3tagbkg) * 2500
	)
	dlong$yield[dlong$hhid == "1091003" & dlong$rep == 2] <- NA

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
