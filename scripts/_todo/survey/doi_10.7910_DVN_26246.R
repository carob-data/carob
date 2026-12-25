# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# threshing_cost: cost of threshing (currency/ha)
# seedbed_cost: cost of preparing the seedbed, without the seed (currency/ha)

carob_script <- function(path) {

"
Socio-Economic Evaluation of Hybrid Rice Cultivation in the Philippines

To estimate yield and profitability of gains in the cultivation of hybrids compared to inbreds.
"

	issues <- "
	The harvest in the costs and the utilization files differs more than 5% for 46 of the 204 household-seasons that can be compared.
	The names M9, M44, M69, MS7 and Mline could not be identified.
"

	notes <- "
	Records with costs are for a variety in a season (\"costs and return.xlsx\"); costs were divided by the area.
	76 parcels that are only in \"Utilization.xlsx\" were added. These have no costs.
	If the harvest differs between the two files, that of the costs file is used; it matches the amounts sold, paid and kept.
	A harvest of 0 (household 83, dry season) is NA.
	Household 73 reported the harvest in \"Utilization.xlsx\" in kg.
	Both seasons are in 2005, as in the project details.
	The labour cost includes the imputed cost of family labour.
	The pesticide cost includes fungicides, molluscicides and rodenticides.
	Coordinates are for the villages. Uncertainty is the distance from the centroid to the farthest point of the village.
	NOT PROCESSED
	Fungicides and molluscicides, because these are not separated.
	Fertilizer has only a cost.
	Amounts of insecticide and herbicide (unit not known) and days of application.
	Days of labour by operation, and the harvest used for rent, wages, seed and home consumption.
	Household members, income by source, perceptions of hybrid rice and hybrid seed availability.
	Extra parcels of households 44, 96 and 100 that could not be matched with the costs.
"

	uri <- "doi:10.7910/DVN/26246"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = "Hossain, M. and Cabrera, E. (2005). Socio-economic evaluation of hybrid rice cultivation at farm level in the Philippines: An analysis of farm survey data. Presented at the 36th Crop Science Society of the Philippines Scientific Conference, 8–10 May 2006, Puerto Princesa, Palawan.",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 85
	)

	r1 <- carobiner::read.excel(ff[basename(ff) == "costs and return.xlsx"])
	r2 <- carobiner::read.excel(ff[basename(ff) == "Household variables.xlsx"])
	r3 <- carobiner::read.excel(ff[basename(ff) == "Utilization.xlsx"])

	elevation <- c("1"="upland", "2"="medium land", "3"="lowland", "12"="upland;medium land", "23"="medium land;lowland")
	tenure <- c("owned", "certificate of land transfer", "share tenant", "leasehold", "mortgaged in")

	d1 <- data.frame(
		hhid = as.character(r1$RECNO),
		landscape_position = unname(elevation[as.character(r1$LANDEL)]),
		land_tenure = tenure[r1$TENURE],
		irrigation = as.character(r1$IRRIG),
		season = c("wet", "dry")[r1$SEASON],
		field_size = r1$AREA,
		name = r1$VAR,
		variety_type = c("hybrid", "inbred")[r1$VARTYP],
		planting_method = c("direct seeding", "transplanting")[r1$MESTB],
		transplanting_days = ifelse(r1$MESTB == 2 & r1$AGEHS > 0, r1$AGEHS, NA),
		seed_rate = r1$SEEDQ / r1$AREA,
		seed_cost = r1$SEEDC / r1$AREA,
		seedbed_cost = (r1$SEEDPR + r1$SBINP) / r1$AREA,
		irrigation_cost = (r1$IRRNIA + r1$IRFUEL + r1$IRHLC + r1$IRFOOD) / r1$AREA,
		land_prep_cost = (r1$LPRENT + r1$LPRANI + r1$LPFUEL + r1$LPHLC + r1$LPFOOD) / r1$AREA,
		planting_cost = (r1$CEBS + r1$CEPBS + r1$CETPL + r1$CEFOOD) / r1$AREA,
		fertilizer_used = r1$FRTCST > 0,
		fertilizer_cost = r1$FRTCST / r1$AREA,
		fertilizer_app_cost = (r1$FAHLC + r1$FAFOOD) / r1$AREA,
		OM_used = r1$OFCST > 0,
		OM_cost = r1$OFCST / r1$AREA,
		insecticide_used = r1$INSCST > 0 | r1$IXAPP > 0,
		insecticide_times = as.integer(r1$IXAPP),
		insecticide_cost = r1$INSCST / r1$AREA,
		insecticide_app_cost = r1$INSHLC / r1$AREA,
		herbicide_used = r1$HXAPP > 0,
		# half of the area
		herbicide_times = as.integer(ifelse(r1$HXAPP == 0.5, 1, r1$HXAPP)),
		herbicide_cost = r1$HERBC / r1$AREA,
		herbicide_app_cost = r1$HHLC / r1$AREA,
		pesticide_used = r1$PSTCST > 0,
		pesticide_cost = r1$PSTCST / r1$AREA,
		weeding_labour_cost = (r1$HWHLC + r1$HWFOOD) / r1$AREA,
		harvest_cost = (r1$HVCST + r1$HVFOOD) / r1$AREA,
		threshing_cost = (r1$THHLC + r1$THFUEL + r1$THFOOD) / r1$AREA,
		labour_cost = r1$LABCST / r1$AREA,
		yield = r1$PROD * r1$WEIGHT / r1$AREA,
		crop_price = r1$PRIKG,
		crop_amount_sold = r1$SOLD * r1$WEIGHT
	)

	# parcels that are not in the costs file
	parcels <- c(17, 91, 92, 97, 109, 111, 114, 118:122, 126, 128, 140:143, 146, 147, 149, 154, 159, 161, 163, 164, 166, 169:172, 
		181, 187, 190, 191, 199, 200, 203, 204, 206, 237, 256, 323, 324, 340, 342, 345, 349:354, 359, 360, 370, 372:374, 
		377:379, 384, 391, 393:395, 400, 419, 426, 427, 430, 431, 433, 460, 462)
	r3 <- r3[r3$NO %in% parcels, ]
	d2 <- data.frame(
		hhid = as.character(r3$RECNO),
		landscape_position = unname(elevation[as.character(r3$LANDEL)]),
		land_tenure = tenure[r3$TENURE],
		irrigation = as.character(r3$IRRIG),
		season = c("wet", "dry")[r3$SEAS],
		field_size = r3$AREAPLT,
		name = r3$VAR,
		variety_type = c("hybrid", "inbred")[r3$VTYP],
		yield = r3$KGPROD / r3$AREAPLT,
		crop_price = r3$PRICE
	)
	d <- carobiner::bindr(d1, d2)

	no_harvest <- d$yield == 0
	d$yield[no_harvest] <- NA
	d$crop_price[d$crop_price == 0] <- NA
	d$crop_amount_sold[no_harvest] <- NA

	d$irrigated <- d$irrigation != "3"
	d$irrigation_source <- unname(c("1"="canal", "2"="unknown", "3"="none", "12"="canal;unknown")[d$irrigation])
	d$irrigation_lifting <- unname(c("1"="gravity", "2"="motorized pump", "12"="gravity;motorized pump")[d$irrigation])

	## standardized variety names
	d$name <- toupper(gsub(" ", "", d$name))
	varieties <- rbind(
		data.frame(name=c("72H", "M1", "M1-72H", "RC72H", "RC72"), variety="PSB Rc72H", variety_alt="Mestizo 1"),
		data.frame(name="M3", variety="NSIC Rc116H", variety_alt="Mestizo 3"),
		data.frame(name=c("ANGELICA", "ANGELINA"), variety="NSIC Rc122", variety_alt="Angelica"),
		data.frame(name="BURDAGOL", variety="PSB Rc34", variety_alt="Burdagol"),
		data.frame(name=c("SL8H", "72H/BIGANTE/MAGILAS/SL8H"), variety=c("SL-8H", "PSB Rc72H;Bigante;Magilas;SL-8H"), variety_alt=NA),
		data.frame(name=c("ANGELICA/RC112", "RC10/PJ7", "RC82/DIKIT"), variety=c("NSIC Rc112;NSIC Rc122", "PSB Rc10;PJ7", "PSB Rc82;Dikit"), variety_alt=NA),
		data.frame(name="RIZALINA/MALAGKIT/RC82", variety="PSB Rc82;Malagkit;Rizalina", variety_alt=NA),
		data.frame(name=c("BIGANTE", "BIOSEED", "ISABELA", "SINANDOMENG", "PILIT"), variety=c("Bigante", "Bioseed", "Isabela", "Sinandomeng", "Pilit"), variety_alt=NA),
		data.frame(name=c("REDB10", "RB10", "WHITEB10", "REDTONNER", "KSB98"), variety=c("Red B10", "Red B10", "White B10", "Red Tonner", "KSB98"), variety_alt=NA),
		data.frame(name=c("2000", "2000RICE", "V2000", "V-2000"), variety=c("2000 Rice", "2000 Rice", "V2000", "V2000"), variety_alt=NA),
		data.frame(name=c("MATATAG3", "MATATAG9", "MASIPAG9", "M9-MS7", "69", "MLINE"), variety=c("Matatag 3", "Matatag 9", "Masipag 9", "M9;MS7", "M69", "Mline"), variety_alt=NA),
		data.frame(name=c("C10", "RC10", "RC14", "RC18", "RC28", "RC34", "RC44", "RC74", "RC82", "RC112"), 
			variety=c("PSB Rc10", "PSB Rc10", "PSB Rc14", "PSB Rc18", "PSB Rc28", "PSB Rc34", "PSB Rc44", "PSB Rc74", "PSB Rc82", "NSIC Rc112"), variety_alt=NA)
	)
	d <- merge(d, varieties, by="name", all.x=TRUE)
	# IR28, PJ21, M9, etc.
	d$variety <- ifelse(is.na(d$variety), d$name, d$variety)

	## household
	sources <- c("1"="dealer", "2"="government", "3"="research institute", "4"="research institute", "5"="seed grower", 
		"6"="cooperative", "7"="other farmer", "8"="own", "9"="seed company", "N"="NGO")
	# codes with more than one digit are more than one source; 10 is NGO
	seed_source <- function(x) {
		x <- strsplit(gsub("^10$", "N", x), "")
		x <- sapply(x, \(i) paste(unique(sources[i]), collapse=";"))
		ifelse(x %in% c("", "NA"), NA, x)
	}
	village <- unique(data.frame(hhid=as.character(r1$RECNO), location=tolower(r1$VIL), cropland=r1$FSIZEha))
	dh <- data.frame(
		hhid = as.character(r2$RECNO),
		is_head = TRUE,
		age = r2$HHAGE,
		education_years = r2$HHEDU,
		hh_size = r2$HHSIZE,
		cropland_owned = r2$LANDOWN
	)
	dh <- merge(dh, village, by="hhid")
	d <- merge(d, dh, by="hhid", all.x=TRUE)
	ds <- rbind(
		data.frame(hhid=as.character(r2$RECNO), variety_type="hybrid", seed_source=seed_source(r2$HYSOURC)),
		data.frame(hhid=as.character(r2$RECNO), variety_type="inbred", seed_source=seed_source(r2$INSOURC))
	)
	d <- merge(d, ds, by=c("hhid", "variety_type"), all.x=TRUE)

	# https://www.philatlas.com/luzon/r02/isabela/cauayan.html
	# https://www.philatlas.com/mindanao/r10/bukidnon/valencia.html
	places <- data.frame(
		name = c("san francisco", "alinam", "batangan", "sinabuagan", "nabag-o", "colonia"),
		adm1 = c("Isabela", "Isabela", "Bukidnon", "Bukidnon", "Bukidnon", "Bukidnon"),
		adm2 = c("Cauayan", "Cauayan", "Valencia", "Valencia", "Valencia", "Valencia"),
		location = c("San Francisco", "Alinam", "Batangan", "Sinabuagan", "Nabag-o", "Colonia"),
		longitude = c(121.7929, 121.7546, 125.1172, 125.2151, 125.1559, 125.1163),
		latitude = c(16.8906, 16.8560, 7.9058, 7.9444, 7.9649, 7.9903),
		geo_uncertainty = c(2665, 1375, 3434, 2203, 2846, 2085)
	)
	d$name <- d$location
	d$location <- NULL
	d <- merge(d, places, by="name", all.x=TRUE)
	d$geo_source <- "https://www.philatlas.com"
	d$geo_from_source <- FALSE
	d$country <- "Philippines"

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$harvest_date <- "2005"
	d$currency <- "PHP"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d[c("name", "irrigation")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
